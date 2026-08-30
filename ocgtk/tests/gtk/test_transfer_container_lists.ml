(** Regression test for transfer-container list returns whose elements were
    wrapped without [g_object_ref_sink].

    [ml_gobject_val_of_ext]'s contract (wrappers.c) is that the caller sinks a
    borrowed pointer before wrapping it, "since the wrapper's finalizer
    unconditionally g_object_unrefs on GC". A
    [transfer-ownership="container"] return hands the caller the list to free
    and *borrows* the elements, so each element needs a reference of its own
    before it becomes an OCaml value.

    [Val_GList_with] sites were emitted without that sink, so every call handed
    out one unbalanced unref per element. It is silent until something
    collects: then a few of the rows are disposed while still parented, GTK
    logs "has a parent GtkListBox during dispose", the selection quietly
    empties, and the process falls over shortly after. Reproducing it needs
    exactly what this test does -- take the list, drop the wrappers, force a
    major collection, and then touch the widgets again.

    [gtk_flow_box_get_selected_children] was patched by hand some time ago and
    is safe; [gtk_list_box_get_selected_rows] is its twin and was simply never
    reached. Both, and the 18 other sites of the same shape, now come from the
    generator. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget
module List_box = Wrappers.List_box
module List_box_row = Wrappers.List_box_row
module Label = Wrappers.Label
module Flow_box = Wrappers.Flow_box
module Flow_box_child = Wrappers.Flow_box_child

let require_gtk = Gtk_test_helpers.require_gtk

let build_list_box n =
  let box = List_box.new_ () in
  List_box.set_selection_mode box `MULTIPLE;
  for i = 1 to n do
    let row = List_box_row.new_ () in
    List_box_row.set_child row
      (Some (Label.new_ (Some (Printf.sprintf "row %d" i)) :> Widget.t));
    List_box.append box (row :> Widget.t)
  done;
  box

(* The whole point is that the wrappers [get_selected_rows] produced are
   dropped before the collection: it is their finalizers that used to unref
   rows the list box still owns. Reading the rows back through
   [get_row_at_index] afterwards is what fails -- by crashing rather than by
   answering wrongly -- if any of them was disposed. *)
let test_list_box_selected_rows_survive_gc () =
  let box = build_list_box 10 in
  List_box.select_all box;
  for _round = 1 to 10 do
    let rows = List_box.get_selected_rows box in
    check int "ten rows selected" 10 (List.length rows);
    check bool "every row reports itself selected" true
      (List.for_all List_box_row.is_selected rows)
  done;
  (* Ten lists' worth of wrappers are now unreachable. *)
  Gc.full_major ();
  Gc.full_major ();
  for i = 0 to 9 do
    match List_box.get_row_at_index box i with
    | None -> failf "row %d disappeared after the collection" i
    | Some row ->
        check int "the row is still at its index" i (List_box_row.get_index row);
        check bool "and is still selected" true (List_box_row.is_selected row)
  done;
  (* And the list box can still answer the same question. *)
  check int "ten rows still selected" 10
    (List.length (List_box.get_selected_rows box))

(* The FlowBox twin, which has been correct for longer, kept as the control:
   if the fix regressed the shape rather than the site, both fail together. *)
let test_flow_box_selected_children_survive_gc () =
  let box = Flow_box.new_ () in
  Flow_box.set_selection_mode box `MULTIPLE;
  for i = 1 to 10 do
    Flow_box.append box (Label.new_ (Some (Printf.sprintf "cell %d" i)) :> Widget.t)
  done;
  Flow_box.select_all box;
  for _round = 1 to 10 do
    let children = Flow_box.get_selected_children box in
    check int "ten children selected" 10 (List.length children);
    check bool "every child reports itself selected" true
      (List.for_all Flow_box_child.is_selected children)
  done;
  Gc.full_major ();
  Gc.full_major ();
  for i = 0 to 9 do
    match Flow_box.get_child_at_index box i with
    | None -> failf "child %d disappeared after the collection" i
    | Some child ->
        check bool "the child is still selected" true
          (Flow_box_child.is_selected child)
  done

(* Ref counts, read directly, are the tighter statement: taking the list must
   leave the box's own reference on each row untouched once the wrappers are
   gone. A missing sink shows up here as a count that walks downwards. *)
let test_taking_the_list_does_not_move_the_count () =
  let box = build_list_box 4 in
  List_box.select_all box;
  (* [get_row_at_index] sinks too, so the wrapper this reads through is itself
     one of the references it counts. That is fine as long as both readings
     are taken the same way and the heap has settled first -- the wrappers the
     rows were built through are still live until it has, and would otherwise
     make the baseline one higher than everything after it. *)
  let count_of_row_0 () =
    match List_box.get_row_at_index box 0 with
    | None -> failf "row 0 disappeared"
    | Some row -> Gobject.get_ref_count row
  in
  Gc.full_major ();
  Gc.full_major ();
  let before = count_of_row_0 () in
  Gc.full_major ();
  for _round = 1 to 20 do
    ignore (List_box.get_selected_rows box : List_box_row.t list)
  done;
  Gc.full_major ();
  Gc.full_major ();
  let after = count_of_row_0 () in
  check int "twenty round trips left the row's refcount where it was" before
    after

let () =
  run "Transfer-container list returns"
    [
      ( "element ownership",
        [
          test_case "ListBox.get_selected_rows survives GC" `Quick
            (require_gtk test_list_box_selected_rows_survive_gc);
          test_case "FlowBox.get_selected_children survives GC" `Quick
            (require_gtk test_flow_box_selected_children_survive_gc);
          test_case "taking the list does not move the refcount" `Quick
            (require_gtk test_taking_the_list_does_not_move_the_count);
        ] );
    ]
