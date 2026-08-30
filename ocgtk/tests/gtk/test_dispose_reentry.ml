(** Regression tests for OCaml re-entry from the GObject wrapper's finalizer.

    [finalize_gobject] in [ocgtk/src/common/wrappers.c] is a custom-block
    finalizer: the OCaml collector calls it, from inside a collection, and it
    drops the wrapper's reference with [g_object_unref]. When that was the last
    reference GTK runs [dispose], and dispose *emits signals* — [destroy] on
    every [GtkWidget], and [notify::] on anything a dispose handler clears. Any
    of those emissions that reaches a closure this binding created lands in
    [ml_closure_marshal], which allocates an [argv] record and then calls
    [caml_callback_exn].

    Calling OCaml — and above all *allocating* — from a custom-block finalizer
    is not something the runtime supports: the collector is already walking the
    heap, and the nested allocation re-enters it. Measured before the fix, with
    no library above this one involved: a handler that only counts survives ten
    disposals, and a handler that allocates a couple of hundred words segfaults
    (three runs, three segfaults, at the same case; on one run a handler
    allocating a single word crashed too, so the threshold is not stable).
    Which of those a downstream application writes is not something it can be
    expected to reason about, so the binding has to make both safe.

    The fix makes [ml_closure_marshal] refuse to call back into OCaml while a
    finalizer is inside [g_object_unref], dropping the emission with a
    [g_warning] instead. It cannot run the handler safely, and the alternative
    — deferring the finalizer's unref to a [g_idle_add] — would make every
    wrapper's disposal depend on a main loop actually iterating, which would
    leak in every program (and every test here) that has none.

    The last case is the control: the same widget, the same handler, destroyed
    by hand rather than by the collector. That one must still fire — the fix is
    scoped to finalization and must not silence ordinary emissions. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget
module Overlay = Wrappers.Overlay
module Label = Wrappers.Label

let require_gtk = Gtk_test_helpers.require_gtk

(* Allocating [n] words of fresh OCaml heap, in a way no optimiser can drop.
   The allocation is the discriminator: a handler that only counts survived the
   old code, and this is what did not. *)
let burn_heap n =
  let acc = ref [] in
  for i = 1 to n do
    acc := string_of_int i :: !acc
  done;
  List.length !acc

(* Build [n] widgets, connect [callback] to their [destroy] signal, and drop
   every reference. Nothing outlives the call but the closures, so the next
   major collection finalizes all [n] wrappers and disposes all [n] widgets. *)
let build_and_drop n ~callback =
  for _i = 1 to n do
    let overlay = Overlay.new_ () in
    let child = Label.new_ (Some "child") in
    Overlay.set_child overlay (Some (child :> Widget.t));
    ignore (Widget.on_destroy (overlay :> Widget.t) ~callback : Gobject.Signal.handler_id)
  done

(* A handler that does nothing but count. This shape already survived before
   the fix; it is here so that a regression that breaks *all* finalization is
   distinguishable from one that breaks only the allocating case. *)
let test_counting_handler () =
  let fired = ref 0 in
  build_and_drop 10 ~callback:(fun () -> incr fired);
  Gc.full_major ();
  check bool "process survived ten finalized widgets" true true

(* The crash. Ten widgets, each with a [destroy] handler that allocates, all
   finalized by one [Gc.full_major]. Before the fix this is a SIGSEGV inside
   the collector; after it, the emissions are refused and the process lives. *)
let test_allocating_handler () =
  let fired = ref 0 in
  build_and_drop 10 ~callback:(fun () ->
      incr fired;
      ignore (burn_heap 200 : int));
  Gc.full_major ();
  check bool "process survived ten allocating destroy handlers" true true

(* Nested: the handler itself collects. Before the fix this is the same crash
   one level deeper; it is kept separate because a fix that merely postponed
   the callback (rather than refusing it) would pass the case above and fail
   this one. *)
let test_handler_that_collects () =
  build_and_drop 10 ~callback:(fun () ->
      ignore (burn_heap 50 : int);
      Gc.full_major ());
  Gc.full_major ();
  check bool "process survived a destroy handler that collects" true true

(* The control, and the half of the contract that is about *not* over-reaching:
   the same signal on the same widget kind, emitted by hand on a widget the
   collector is not touching, must still reach its handler. (Emitting rather
   than disposing because this binding exposes no [Widget.destroy] and no
   [Gobject.unref] — see the module docstring of the sibling suites; the
   emission is what the marshaller sees either way.) *)
let test_explicit_destroy_still_fires () =
  let fired = ref 0 in
  let overlay = Overlay.new_ () in
  ignore
    (Widget.on_destroy
       (overlay :> Widget.t)
       ~callback:(fun () ->
         incr fired;
         ignore (burn_heap 200 : int))
      : Gobject.Signal.handler_id);
  (* Not a collection: this emission comes from the main thread with no
     finalizer on the stack, so the marshaller must let it through. *)
  Gobject.Signal.emit_by_name (overlay :> Widget.t) ~name:"destroy";
  check int "explicit destroy fired its handler once" 1 !fired

(* And the same widget kind again afterwards, to prove the refusal is scoped to
   the finalizer and does not latch: a suppression flag that was set and never
   cleared would pass every test above and fail here. *)
let test_emissions_after_a_collection_still_fire () =
  build_and_drop 10 ~callback:(fun () -> ignore (burn_heap 200 : int));
  Gc.full_major ();
  let fired = ref 0 in
  let overlay = Overlay.new_ () in
  ignore
    (Widget.on_destroy (overlay :> Widget.t) ~callback:(fun () -> incr fired)
      : Gobject.Signal.handler_id);
  Gobject.Signal.emit_by_name (overlay :> Widget.t) ~name:"destroy";
  check int "an explicit destroy after a collection still fires" 1 !fired

let () =
  run "GObject finalizer re-entry"
    [
      ( "dispose during finalization",
        [
          test_case "counting destroy handler" `Quick
            (require_gtk test_counting_handler);
          test_case "allocating destroy handler" `Quick
            (require_gtk test_allocating_handler);
          test_case "destroy handler that collects" `Quick
            (require_gtk test_handler_that_collects);
          test_case "hand-emitted destroy still fires" `Quick
            (require_gtk test_explicit_destroy_still_fires);
          test_case "emissions after a collection still fire" `Quick
            (require_gtk test_emissions_after_a_collection_still_fire);
        ] );
    ]
