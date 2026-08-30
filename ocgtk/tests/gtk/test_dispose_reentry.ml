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
    finalizer is inside [g_object_unref], dropping the emission and saying so
    once per process, at [G_LOG_LEVEL_MESSAGE] — a level
    [G_DEBUG=fatal-warnings] does not make fatal, which the first case below
    asserts directly. It cannot run the handler safely, and the alternative —
    deferring the finalizer's unref to a [g_idle_add] — would make every
    wrapper's disposal depend on a main loop actually iterating, which would
    leak in every program (and every test here) that has none.

    Three finalizers can reach [g_object_unref], not one, and all three hold
    the counter: [finalize_gobject]'s own unref, [finalize_gvalue]'s
    [g_value_unset] (an object-typed GValue owns a strong reference, and
    [ml_g_object_get_property] hands OCaml one routinely), and
    [finalize_gir_record]'s [g_boxed_free] (a boxed type's free function is
    arbitrary C and several release object references). The GValue route has
    its own cases below, because it was reachable with the counter at zero
    when only [finalize_gobject] held it.

    The controls are the last two: the same widget, the same handler,
    destroyed by hand rather than by the collector. Those must still fire —
    the fix is scoped to finalization and must not silence ordinary
    emissions. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget
module Overlay = Wrappers.Overlay
module Label = Wrappers.Label
module Box = Wrappers.Box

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

(* ------------------------------------------------------------------ *)
(* The report's level, asserted directly.

   The contract is that refusing an emission must not be able to kill a
   program that was fine before the guard existed. A non-allocating
   dispose-time handler used to run; it now merely stops running, and turning
   that into an abort would trade a silent behaviour change for a crash. So
   the report goes out once at G_LOG_LEVEL_MESSAGE, which neither
   G_DEBUG=fatal-warnings nor the usual g_log_set_always_fatal
   (G_LOG_LEVEL_WARNING) covers -- both are WARNING and CRITICAL.

   This was first written as a second `dune` invocation of this binary under
   G_DEBUG=fatal-warnings. That was wrong, and hermetically so: the env var is
   PROCESS-WIDE and makes every warning fatal, including ones this binding
   does not emit and cannot prevent. In a nix build sandbox GTK reliably emits

     Gtk-WARNING **: Unable to acquire session bus: Could not connect: ...

   during the first widget interaction, so the run aborted (exit 134) on a
   warning that has nothing to do with the guard. Asserting the level in
   process is narrower AND stronger: it pins which level we emit, rather than
   observing that one particular environment happened not to abort.

   MUST STAY FIRST. The report is once per process by design; a later case
   would see the G_LOG_LEVEL_DEBUG follow-up instead, and the level assertion
   below would fail loudly rather than silently pass. *)
let test_report_level_is_not_fatal_under_fatal_warnings () =
  let module H = Gobject_test_helpers in
  H.capture_reports_start ();
  let fired = ref 0 in
  build_and_drop 4 ~callback:(fun () -> incr fired);
  Gc.full_major ();
  let after_first = H.captured_report_count () in
  check bool "the refusal was reported at all" true (after_first >= 1);
  check int "and no handler ran" 0 !fired;
  (* The level, which is the whole contract. *)
  let level = H.captured_report_level 0 in
  check int "the first report is at G_LOG_LEVEL_MESSAGE"
    (H.log_level_message ()) level;
  check int "so G_DEBUG=fatal-warnings would not abort on it" 0
    (level land H.fatal_warnings_mask ());
  (* The rate limit: the marshaller reports every drop, but only the first
     one is a MESSAGE. The rest are DEBUG, which the default handler
     discards -- that is what turned a per-emission stderr flood into one
     line. *)
  check int "exactly one MESSAGE so far" 1 (H.captured_message_count ());
  check int "every later report in the batch is DEBUG" (H.log_level_debug ())
    (H.captured_report_level (after_first - 1));
  build_and_drop 4 ~callback:(fun () -> incr fired);
  Gc.full_major ();
  check bool "a later batch is still reported" true
    (H.captured_report_count () > after_first);
  check int "and still exactly one MESSAGE in the process" 1
    (H.captured_message_count ());
  check int "the later batch is DEBUG too" (H.log_level_debug ())
    (H.captured_report_level after_first);
  check int "still no handler ran" 0 !fired;
  H.capture_reports_stop ()

(* A handler that does nothing but count. This shape already survived before
   the fix; it is here so that a regression that breaks *all* finalization is
   distinguishable from one that breaks only the allocating case. *)
let test_counting_handler () =
  let fired = ref 0 in
  build_and_drop 10 ~callback:(fun () -> incr fired);
  Gc.full_major ();
  check bool "process survived ten finalized widgets" true true;
  (* The contract, not just survival: before the fix this handler DID run,
     ten times out of ten (it is the shape that happened to be safe). Zero is
     what "the emission is dropped" means, and a future fix that runs the
     handler some other unsafe way would pass the survival check and fail
     this one. *)
  check int "no handler ran during finalization" 0 !fired

(* The crash. Ten widgets, each with a [destroy] handler that allocates, all
   finalized by one [Gc.full_major]. Before the fix this is a SIGSEGV inside
   the collector; after it, the emissions are refused and the process lives. *)
let test_allocating_handler () =
  let fired = ref 0 in
  build_and_drop 10 ~callback:(fun () ->
      incr fired;
      ignore (burn_heap 200 : int));
  Gc.full_major ();
  check bool "process survived ten allocating destroy handlers" true true;
  check int "no handler ran during finalization" 0 !fired

(* Nested: the handler itself collects. Before the fix this is the same crash
   one level deeper; it is kept separate because a fix that merely postponed
   the callback (rather than refusing it) would pass the case above and fail
   this one. *)
let test_handler_that_collects () =
  let fired = ref 0 in
  build_and_drop 10 ~callback:(fun () ->
      incr fired;
      ignore (burn_heap 50 : int);
      Gc.full_major ());
  Gc.full_major ();
  check bool "process survived a destroy handler that collects" true true;
  check int "no handler ran during finalization" 0 !fired

(* ------------------------------------------------------------------ *)
(* The second route to the same crash: a GValue holding the last reference.

   finalize_gvalue calls g_value_unset, which on an object-typed GValue is a
   g_object_unref. Nothing about that is exotic -- Gobject.Property.get_value
   fills an OCaml-held GValue and g_object_get_property takes a strong
   reference, which is exactly how a consumer reads a property the binding
   does not expose -- and the GValue's custom block can easily outlive every
   wrapper for the object inside it.

   Reaching it deterministically takes two collections. The first finalizes
   the widget wrappers while the GValues still hold their references, so
   nothing is disposed yet; only then are the GValues themselves dropped, so
   the LAST unref is guaranteed to be finalize_gvalue's rather than
   finalize_gobject's (which was already guarded, and would mask the bug). *)

let widget_gtype = lazy (Gobject.Type.from_name "GtkWidget")

(* Park a labelled child, with an allocating [destroy] handler, inside a
   GValue and let every widget wrapper go. *)
let child_parked_in_a_gvalue ~fired =
  let child = Label.new_ (Some "parked") in
  ignore
    (Widget.on_destroy
       (child :> Widget.t)
       ~callback:(fun () ->
         incr fired;
         ignore (burn_heap 200 : int))
      : Gobject.Signal.handler_id);
  let box = Box.new_ `VERTICAL 0 in
  Box.append box (child :> Widget.t);
  let gv = Gobject.Value.create (Lazy.force widget_gtype) in
  Gobject.Value.set_object gv (Some (child :> Widget.t));
  (* The box keeps no claim on it, so the GValue is the only owner left once
     the wrappers are gone. *)
  Box.remove box (child :> Widget.t);
  gv

let test_gvalue_holding_the_last_reference () =
  let fired = ref 0 in
  (let gvalues = List.init 10 (fun _ -> child_parked_in_a_gvalue ~fired) in
   (* Widget wrappers only: the GValues are still live and still own the
      labels, so this collection disposes nothing. *)
   Gc.full_major ();
   Gc.full_major ();
   ignore (Sys.opaque_identity gvalues));
  (* Now the GValues go, and finalize_gvalue does the last unref. Without the
     counter on that path, this is the segfault. *)
  Gc.full_major ();
  Gc.full_major ();
  check bool "process survived ten GValue-owned disposals" true true;
  check int "no handler ran during GValue finalization" 0 !fired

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
          (* First, and see its comment for why. *)
          test_case "the dropped-emission report is not fatal-warnings fatal"
            `Quick
            (require_gtk test_report_level_is_not_fatal_under_fatal_warnings);
          test_case "counting destroy handler" `Quick
            (require_gtk test_counting_handler);
          test_case "allocating destroy handler" `Quick
            (require_gtk test_allocating_handler);
          test_case "destroy handler that collects" `Quick
            (require_gtk test_handler_that_collects);
          test_case "GValue holding the last reference" `Quick
            (require_gtk test_gvalue_holding_the_last_reference);
          test_case "hand-emitted destroy still fires" `Quick
            (require_gtk test_explicit_destroy_still_fires);
          test_case "emissions after a collection still fire" `Quick
            (require_gtk test_emissions_after_a_collection_still_fire);
        ] );
    ]
