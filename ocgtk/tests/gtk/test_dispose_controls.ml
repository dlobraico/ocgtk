(** Gobject.run_dispose and Gobject.unref, exercised.

    Both existed in C with no [val]; test_dispose_reentry had to emit
    "destroy" by hand to provoke teardown. These cases pin the newly
    exposed controls: run_dispose releases an object's references to
    other objects immediately while the wrapper's own reference survives,
    and unref balances an explicit reference taken on the C side. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget
module Window = Wrappers.Window
module Box = Wrappers.Box
module Label = Wrappers.Label

let require_gtk = Gtk_test_helpers.require_gtk

let test_run_dispose_releases_children () =
  let box = Box.new_ `VERTICAL 0 in
  let child = Label.new_ (Some "child") in
  Box.append box (child :> Widget.t);
  check int "parenting adds the box's reference" 2
    (Gobject.get_ref_count child);
  Gobject.run_dispose box;
  (* Dispose unparented the child: only our wrapper's reference is left,
     and the box — still alive, wrapper reference untouched — no longer
     answers for it. *)
  check int "dispose released the box's reference to its child" 1
    (Gobject.get_ref_count child);
  check bool "the disposed box is still a readable object" true
    (String.equal "GtkBox" (Gobject.Type.name (Gobject.get_type box)))

let test_unref_balances_an_explicit_ref () =
  let label = Label.new_ (Some "x") in
  check int "fresh label at one reference" 1 (Gobject.get_ref_count label);
  Gobject.ref_ label;
  check int "explicit ref raises the count" 2 (Gobject.get_ref_count label);
  Gobject.unref label;
  check int "unref balances it" 1 (Gobject.get_ref_count label)

let test_window_destroy_is_bound () =
  (* The backlog listed gtk_window_destroy as unbound; it is generated on
     this branch — pin that so the claim stays true. *)
  let w = Window.new_ () in
  Window.destroy w;
  check bool "destroyed window wrapper still readable" true
    (String.equal "GtkWindow" (Gobject.Type.name (Gobject.get_type w)))

let () =
  run "Dispose controls"
    [
      ( "run_dispose and unref",
        [
          test_case "run_dispose releases references to children" `Quick
            (require_gtk test_run_dispose_releases_children);
          test_case "unref balances an explicit ref" `Quick
            (require_gtk test_unref_balances_an_explicit_ref);
          test_case "Window.destroy is bound and callable" `Quick
            (require_gtk test_window_destroy_is_bound);
        ] );
    ]
