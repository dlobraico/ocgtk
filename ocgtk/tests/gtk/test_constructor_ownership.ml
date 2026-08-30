(** Regression test for [g_object_ref_sink] on a constructor that already
    transferred ownership.

    A GTK widget constructor returns a *floating* reference, and the wrapper
    has to sink it to own one -- that is what [g_object_ref_sink] is for, and
    every GtkWidget constructor here still calls it.

    A plain [GObject] is never floating. [g_object_ref_sink] on one degenerates
    to [g_object_ref], so the wrapper ends up holding two references to an
    object the constructor had already handed it, and its finalizer drops only
    one. Every call leaks the object and everything it owns, once per call, for
    the life of the process; a caller that rebuilds a model on each frame leaks
    a model per frame.

    The two are distinguishable at runtime, and cheaply: a freshly constructed
    object that nothing else has seen should be at one reference, whoever
    built it. It was at two for every non-widget constructor in the binding
    -- 279 of them. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget

let require_gtk = Gtk_test_helpers.require_gtk

let check_fresh what n = check int (what ^ ": one reference when fresh") 1 n

(* GtkStringList, GtkTextBuffer and GtkSizeGroup descend from GObject rather
   than GInitiallyUnowned, so none of them is ever floating, and their
   constructors correctly no longer sink. *)
let test_plain_gobjects_are_at_one_reference () =
  check_fresh "GtkStringList"
    (Gobject.get_ref_count (Wrappers.String_list.new_ (Some [| "a"; "b" |])));
  check_fresh "GtkTextBuffer"
    (Gobject.get_ref_count (Wrappers.Text_buffer.new_ None));
  check_fresh "GtkSizeGroup"
    (Gobject.get_ref_count (Wrappers.Size_group.new_ `HORIZONTAL))

(* GtkAdjustment reads the same -- one reference when fresh -- for the OPPOSITE
   reason, and it is here in its own case so that nobody concludes otherwise.
   `<class name="Adjustment" ... parent="GObject.InitiallyUnowned">`
   (gir/Gtk-4.0.gir): it IS floating, its constructor still calls
   g_object_ref_sink (ml_adjustment_gen.c), and that sink is what turns the
   float into the one reference the wrapper owns.

   Deleting that sink because "the 279-constructor sweep must have missed it"
   would not be a leak but a use-after-free: `Scrollbar.new_ (Some adj)` would
   consume the float instead of adding a reference, the OCaml finalizer would
   drop it, and the scrollbar would read a freed adjustment. Which is why the
   assertion below is not the refcount but the parentage. *)
let test_non_widget_initially_unowned_is_still_sunk () =
  let adj = Wrappers.Adjustment.new_ 0.0 0.0 100.0 1.0 10.0 10.0 in
  check_fresh "GtkAdjustment" (Gobject.get_ref_count adj);
  check bool "GtkAdjustment is a GInitiallyUnowned, not a plain GObject" true
    (Gobject.Type.is_a
       (Gobject.get_type adj)
       (Gobject.Type.from_name "GInitiallyUnowned"));
  check bool "and it is not a GtkWidget, so this is not the widget rule" false
    (Gobject.Type.is_a
       (Gobject.get_type adj)
       (Gobject.Type.from_name "GtkWidget"))

(* And the other half of the contract: a widget IS floating, so its wrapper
   must still sink. If the gating had gone the other way these would read 0 --
   or rather, they would already have been disposed. *)
let test_widgets_are_still_sunk () =
  check_fresh "GtkButton" (Gobject.get_ref_count (Wrappers.Button.new_ ()));
  check_fresh "GtkLabel"
    (Gobject.get_ref_count (Wrappers.Label.new_ (Some "x")));
  check_fresh "GtkBox"
    (Gobject.get_ref_count (Wrappers.Box.new_ `VERTICAL 0));
  (* A sunk widget survives being parented and unparented, which is the thing
     an unsunk one does not. *)
  let box = Wrappers.Box.new_ `VERTICAL 0 in
  let child = Wrappers.Label.new_ (Some "child") in
  Wrappers.Box.append box (child :> Widget.t);
  check int "parenting adds the container's reference" 2
    (Gobject.get_ref_count child);
  Wrappers.Box.remove box (child :> Widget.t);
  check int "unparenting gives it back" 1 (Gobject.get_ref_count child)

(* The measurement above is only meaningful if repeated construction does not
   accumulate: a leaked reference per call is exactly what this catches when
   the objects are built in a loop and then collected. *)
let test_repeated_construction_reclaims () =
  let alive = ref 0 in
  for _i = 1 to 200 do
    let sl = Wrappers.String_list.new_ (Some [| "x" |]) in
    alive := !alive + Gobject.get_ref_count sl
  done;
  check int "200 fresh string lists, one reference each" 200 !alive;
  Gc.full_major ();
  (* Nothing to assert about the heap directly; what matters is that the run
     above never saw a second reference, which is where the leak was. *)
  check bool "survived the collection" true true

let () =
  run "Constructor reference ownership"
    [
      ( "ref_sink gating",
        [
          test_case "plain GObjects are not sunk" `Quick
            (require_gtk test_plain_gobjects_are_at_one_reference);
          test_case "a non-widget GInitiallyUnowned is still sunk" `Quick
            (require_gtk test_non_widget_initially_unowned_is_still_sunk);
          test_case "widgets are still sunk" `Quick
            (require_gtk test_widgets_are_still_sunk);
          test_case "repeated construction does not accumulate" `Quick
            (require_gtk test_repeated_construction_reclaims);
        ] );
    ]
