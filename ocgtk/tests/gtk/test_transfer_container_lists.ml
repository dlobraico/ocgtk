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
    generator.

    [gtk_builder_get_objects] is the same defect one file away, and the sweep
    missed it. Its elements are a bare [GObject.Object] rather than a typed
    class, and those two GObject-namespace types are mapped by hand (there is no
    [GObject-2.0.gir] in the checkout) with [transfer_strategy = Ts_none] --
    which reads as "ownership-agnostic value" to the generator's
    borrowed-element branch and to its return-value [ref_sink] rule alike. So
    the same hole was open on the scalar return path too, at
    [gtk_builder_get_object] among eleven others, and the two together are
    vicious: take the objects, read one back, drop both, collect, and
    GtkBuilder's own objects are disposed under it -- "GtkLabel ... has a parent
    GtkBox ... during dispose" -- after which GtkBox's dispose drain loop spins
    on the freed child forever. (Measured: an infinite [gtk_widget_unparent]
    assertion loop, 2 GB of stderr in thirty seconds.) The mapping now says
    [Ts_gobject], which is what the type is. *)

open Alcotest
open Ocgtk_gtk.Gtk
module Widget = Wrappers.Widget
module List_box = Wrappers.List_box
module List_box_row = Wrappers.List_box_row
module Label = Wrappers.Label
module Flow_box = Wrappers.Flow_box
module Flow_box_child = Wrappers.Flow_box_child
module Builder = Wrappers.Builder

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

(* ---------------------------------------------------------------- *)
(* gtk_builder_get_objects: a bare-GObject element list                *)

let builder_xml =
  {xml|<interface>
  <object class="GtkBox" id="box">
    <property name="orientation">vertical</property>
    <child><object class="GtkLabel" id="lbl">
      <property name="label">hello</property>
    </object></child>
  </object>
</interface>|xml}

let a_builder () = Builder.new_from_string builder_xml (-1)

let object_named b name =
  match Builder.get_object b name with
  | None -> failf "the builder lost its object %S" name
  | Some o -> o

(* GtkBuilder keeps a reference to every object it constructed and its doc
   says so out loud -- "this function does not increment the reference counts
   of the returned objects". Reading the type name back is the liveness
   assertion: if a wrapper's finalizer dropped the builder's own reference,
   G_OBJECT_TYPE reads freed memory. *)
let test_builder_objects_survive_gc () =
  let b = a_builder () in
  for _round = 1 to 10 do
    let objects = Builder.get_objects b in
    check bool "the builder reports its objects" true (List.length objects >= 2)
  done;
  (* Ten lists' worth of wrappers are now unreachable. *)
  Gc.full_major ();
  Gc.full_major ();
  check string "the label the builder built is still a GtkLabel" "GtkLabel"
    (Gobject.Type.name (Gobject.get_type (object_named b "lbl")));
  check string "and so is the box" "GtkBox"
    (Gobject.Type.name (Gobject.get_type (object_named b "box")));
  (* And the builder can still answer the same question. *)
  check bool "get_objects still works" true
    (List.length (Builder.get_objects b) >= 2)

(* ---------------------------------------------------------------- *)
(* Refcount invariance, the technique that generalises.               *)

(* [refcount_invariant ~name ~read ~take] takes the list [rounds] times and
   asserts the count of the object [read] answers has not moved. Both readings
   go through the same accessor, and the heap is settled first, so the wrapper
   this reads through is one of the references it counts on both sides.

   A missing element reference shows up here as a count that walks downwards,
   which is the tighter statement than "it did not crash" -- and it is the
   part worth repeating per site. Only three sites use it so far; the other
   twenty-one transfer-container list returns are unpinned. *)
let refcount_invariant ?(rounds = 20) ~name ~read ~take () =
  Gc.full_major ();
  Gc.full_major ();
  let before = Gobject.get_ref_count (read ()) in
  Gc.full_major ();
  for _round = 1 to rounds do
    take ()
  done;
  Gc.full_major ();
  Gc.full_major ();
  let after = Gobject.get_ref_count (read ()) in
  check int
    (Printf.sprintf "%s: %d round trips left the refcount where it was" name
       rounds)
    before after

(* Unlike the ListBox and FlowBox cases, this one holds ONE wrapper live and
   reads the count through it rather than re-reading through the accessor.
   gtk_builder_get_object is on the same return path this commit fixes, so
   re-reading would fold that fix's effect into the measurement instead of
   get_objects'. Held live, its own contribution is the same constant on both
   sides and cancels, whichever way the return path behaves. *)
let test_builder_get_objects_does_not_move_the_count () =
  let b = a_builder () in
  let lbl = object_named b "lbl" in
  refcount_invariant
    ~name:"Builder.get_objects"
      (* [b] has to stay reachable from the reading side too: the builder holds
       one of the references being counted, and collecting it destroys the box
       and with it the label, so the second reading would be of freed memory
       rather than of a count that moved. *)
    ~read:(fun () ->
      ignore (Sys.opaque_identity b);
      Sys.opaque_identity lbl)
    ~take:(fun () -> ignore (Builder.get_objects b : _ Gobject.obj list))
    ()

let test_flow_box_children_do_not_move_the_count () =
  let box = Flow_box.new_ () in
  Flow_box.set_selection_mode box `MULTIPLE;
  for i = 1 to 4 do
    Flow_box.append box
      (Label.new_ (Some (Printf.sprintf "cell %d" i)) :> Widget.t)
  done;
  Flow_box.select_all box;
  refcount_invariant ~name:"FlowBox.get_selected_children"
    ~read:(fun () ->
      match Flow_box.get_child_at_index box 0 with
      | None -> failf "child 0 disappeared"
      | Some c -> c)
    ~take:(fun () ->
      ignore (Flow_box.get_selected_children box : Flow_box_child.t list))
    ()

let () =
  run "Transfer-container list returns"
    [
      ( "element ownership",
        [
          test_case "ListBox.get_selected_rows survives GC" `Quick
            (require_gtk test_list_box_selected_rows_survive_gc);
          test_case "FlowBox.get_selected_children survives GC" `Quick
            (require_gtk test_flow_box_selected_children_survive_gc);
          test_case "Builder.get_objects survives GC" `Quick
            (require_gtk test_builder_objects_survive_gc);
          test_case "taking the list does not move the refcount" `Quick
            (require_gtk test_taking_the_list_does_not_move_the_count);
          test_case "Builder.get_objects does not move the refcount" `Quick
            (require_gtk test_builder_get_objects_does_not_move_the_count);
          test_case "FlowBox children do not move the refcount" `Quick
            (require_gtk test_flow_box_children_do_not_move_the_count);
        ] );
    ]
