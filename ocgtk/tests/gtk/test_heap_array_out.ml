(** The heap-array out-parameter class, at runtime (fix round 1, C1).

    gdk_display_map_keyval returns a transfer-full heap array of
    GdkKeymapKey; the old stub wrapped each element as an INTERIOR
    pointer of that block and then g_free'd the whole block — every
    element read was a use-after-free, and every element's finalizer
    later g_free'd an interior pointer of an already-freed allocation,
    which glibc aborts on. GdkKeymapKey exposes no accessors, so the
    observable proof is exactly that abort's absence: take the array,
    drop it, collect hard, and take it again. Under the old stub the
    first major collection after dropping kills the process. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget
module Label = Wrappers.Label
module Display = Ocgtk_gdk.Gdk.Wrappers.Display

let require_gtk = Gtk_test_helpers.require_gtk
let keyval_a = 0x61

let test_map_keyval_survives_collection () =
  let label = Label.new_ (Some "x") in
  let display = Widget.get_display (label :> Widget.t) in
  let take () =
    let found, keys, _entries = Display.map_keyval display keyval_a in
    check bool "the keymap maps 'a'" true found;
    check bool "at least one key" true (Array.length keys >= 1);
    Array.length keys
  in
  let n0 = take () in
  (* Drop the wrappers and collect: each element finalizer runs. The old
     stub's finalizers g_free'd interior pointers of a freed block here —
     glibc abort, ten times out of ten. *)
  Gc.full_major ();
  Gc.full_major ();
  let n1 = take () in
  check int "the mapping is stable across the collection" n0 n1;
  Gc.full_major ()

let () =
  run "Heap array out-params"
    [
      ( "gdk_display_map_keyval",
        [
          test_case "elements survive their block and a GC" `Quick
            (require_gtk test_map_keyval_survives_collection);
        ] );
    ]
