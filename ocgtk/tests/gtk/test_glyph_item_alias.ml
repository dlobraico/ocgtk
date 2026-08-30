(** Glyph_item.apply_attrs must not free the record its caller still owns.

    [pango_glyph_item_apply_attrs] is transfer-full on both ends: it takes
    ownership of the glyph item, and the caller owns the returned list and its
    elements. Both are in the GIR. What is only in the prose is that the two are
    the SAME pointer -- "it will be reused as one of the elements in the list".

    The generated stub wraps each element with [Val_PangoGlyphItem], which
    [g_boxed_copy]es, so before the [(return-aliases-instance)] override the
    transfer-full cleanup path freed every original beside the list nodes --
    including the one the caller's own wrapper still owns and will
    [g_boxed_free] again on collection. That is a dangling [self] the moment
    [apply_attrs] returns and a double free at the next major collection.

    Without the fix, [reading the original back] is a use-after-free and
    [forcing a collection] is a double free. Under glibc the second aborts the
    process; the first usually returns garbage, so the count assertion is the
    deterministic half and the collection is the loud half. *)

open Alcotest
open Gtk_test_helpers
module Glyph_item = Ocgtk_pango.Pango.Wrappers.Glyph_item
module Attr_list = Ocgtk_pango.Pango.Wrappers.Attr_list

external make_glyph_item : 'a -> string -> Glyph_item.t
  = "ml_test_make_glyph_item"

external num_chars : Glyph_item.t -> int = "ml_test_glyph_item_num_chars"

let text = "hello glyph item"
let expected_chars = String.length text

(* A widget is only a source of a PangoContext here; it is never shown. *)
let shaped () =
  let label = Ocgtk_gtk.Gtk.Wrappers.Label.new_ (Some text) in
  make_glyph_item label text

(* An empty attribute list splits nothing, so the returned list is exactly
   one element and that element IS the instance. The minimal aliasing case,
   and the one where a per-element free is unambiguously wrong. *)
let test_original_survives_apply_attrs () =
  let gi = shaped () in
  check int "the original is shaped as expected" expected_chars (num_chars gi);
  let parts = Glyph_item.apply_attrs gi text (Attr_list.new_ ()) in
  check bool "apply_attrs returned at least one part" true
    (List.length parts >= 1);
  (* The instance's own pointer must still be readable: with the free loop
     this read is a use-after-free. *)
  check int "the original is still readable after apply_attrs" expected_chars
    (num_chars gi);
  (* Every returned part is an independent g_boxed_copy and must be readable
     too. *)
  List.iteri
    (fun i p ->
      check bool
        (Printf.sprintf "part %d has a live item" i)
        true
        (num_chars p > 0))
    parts

(* Dropping the parts and collecting runs their finalizers. With the free
   loop, those pointers were already freed by the stub, so this is where the
   double free lands. *)
let test_collecting_the_parts_does_not_double_free () =
  let gi = shaped () in
  (let parts = Glyph_item.apply_attrs gi text (Attr_list.new_ ()) in
   ignore (List.length parts));
  Gc.full_major ();
  Gc.full_major ();
  check int "the original outlives the parts" expected_chars (num_chars gi)

(* And the instance's own wrapper must be collectable exactly once. *)
let test_collecting_the_original_does_not_double_free () =
  (let gi = shaped () in
   let parts = Glyph_item.apply_attrs gi text (Attr_list.new_ ()) in
   ignore (List.length parts));
  Gc.full_major ();
  Gc.full_major ();
  check bool "survived collecting both ends" true true

(* Twenty rounds: one leaked element per round is fine, a double free is not. *)
let test_repeated_apply_attrs () =
  for _ = 1 to 20 do
    let gi = shaped () in
    let parts = Glyph_item.apply_attrs gi text (Attr_list.new_ ()) in
    check int "original intact in round" expected_chars (num_chars gi);
    ignore (List.length parts)
  done;
  Gc.full_major ()

let () =
  run "Pango GlyphItem aliasing"
    [
      ( "apply_attrs aliases its instance",
        [
          test_case "the original survives apply_attrs" `Quick
            (require_gtk test_original_survives_apply_attrs);
          test_case "collecting the parts does not double free" `Quick
            (require_gtk test_collecting_the_parts_does_not_double_free);
          test_case "collecting the original does not double free" `Quick
            (require_gtk test_collecting_the_original_does_not_double_free);
          test_case "twenty rounds" `Quick
            (require_gtk test_repeated_apply_attrs);
        ] );
    ]
