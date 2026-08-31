(** Ref-counted non-GObject fundamentals at runtime.

    GtkExpression is a ref-counted GTypeInstance hierarchy that is NOT a
    GObject. The old wrappers finalized one with
    [g_object_unref(G_OBJECT(ptr))] — an invalid cast GLib reports as a
    CRITICAL from GLib-GObject on every collection, plus a leak (the real
    unref never ran) — and the old stubs [g_object_ref_sink]'d borrowed
    expression returns, the same invalid cast on the way in. The fixed
    wrappers go through [ml_refcounted_val_of_ext] with
    [gtk_expression_unref] captured as the finalizer.

    These cases construct, collect and use expressions while a log
    handler (the C stub in test_refcounted_fundamentals_stubs.c) counts
    GLib-GObject/Gtk warnings and criticals: the count must stay zero.
    gtk_drop_down_get_selected_item's option contract rides along — it is
    the other half of the same backlog entry. *)

(* Declared before [open Ocgtk_gtk.Gtk], which shadows [unit]. *)
external criticals_start : unit -> unit = "ml_test_criticals_start"
external criticals_count : unit -> int = "ml_test_criticals_count"
external classify_int : 'a -> int = "caml_ocgtk_classify"

open Alcotest
open Ocgtk_gtk.Gtk
module Drop_down = Wrappers.Drop_down
module Expression = Wrappers.Expression
module Object_expression = Wrappers.Object_expression
module Property_expression = Wrappers.Property_expression
module String_object = Wrappers.String_object
module String_list = Wrappers.String_list

let require_gtk = Gtk_test_helpers.require_gtk

(* Mirrors OCGTK_KIND_REFCOUNTED in value_kinds.h. *)
let kind_refcounted = 8

let check_no_criticals label =
  check int (label ^ ": no GLib criticals or warnings") 0 (criticals_count ())

(* GtkStringObject registers its GType the first time one is built. *)
let string_object_gtype () =
  let so = String_object.new_ "register-the-type" in
  Gobject.get_type so

let make_property_expression () =
  Property_expression.new_ (string_object_gtype ()) None "string"

let test_expressions_collect_cleanly () =
  criticals_start ();
  let target = String_list.new_ (Some [| "watched" |]) in
  let churn () =
    for _ = 1 to 200 do
      ignore
        (Sys.opaque_identity
           (Object_expression.new_ (target :> [ `object_ ] Gobject.obj)));
      ignore (Sys.opaque_identity (make_property_expression ()))
    done
  in
  churn ();
  Gc.full_major ();
  Gc.full_major ();
  (* 400 wrappers finalized: the broken finalizer criticized once per
     expression; the real gtk_expression_unref is silent. *)
  check_no_criticals "400 expressions constructed and collected"

let test_expression_wrapper_classifies_as_refcounted () =
  criticals_start ();
  let e = make_property_expression () in
  check int "a GtkExpression wrapper is KIND_REFCOUNTED" kind_refcounted
    (classify_int e);
  check_no_criticals "classification"

let test_borrowed_expression_return_survives_collection () =
  criticals_start ();
  let dd = Drop_down.new_from_strings [| "alpha"; "beta" |] in
  check bool "fresh drop-down has no expression" true
    (Option.is_none (Drop_down.get_expression dd));
  Drop_down.set_expression dd
    (Some (make_property_expression () :> Expression.t));
  (* The setter's argument was transfer-none from the caller's side: our
     wrapper still owns its reference, and collecting it must not kill
     the expression the drop-down now also holds. *)
  Gc.full_major ();
  let got = Drop_down.get_expression dd in
  check bool "a set expression reads back as Some" true (Option.is_some got);
  (* And the borrowed return is genuinely alive: evaluating it against a
     GtkStringObject yields that object's "string" property. *)
  (match got with
  | None -> ()
  | Some e ->
      let so = String_object.new_ "alpha" in
      let v = Gobject.Value.create (Gobject.Type.from_name "gchararray") in
      check bool "the read-back expression evaluates" true
        (Expression.evaluate e (Some (so :> [ `object_ ] Gobject.obj)) v);
      check string "and produces the property's value" "alpha"
        (Gobject.Value.get_string v));
  Drop_down.set_expression dd None;
  check bool "clearing the expression reads back as None" true
    (Option.is_none (Drop_down.get_expression dd));
  check_no_criticals "set/get/evaluate/clear round-trip"

let test_get_selected_item_option_contract () =
  criticals_start ();
  let empty = Drop_down.new_from_strings [||] in
  check bool "no items: get_selected_item is None" true
    (Option.is_none (Drop_down.get_selected_item empty));
  let dd = Drop_down.new_from_strings [| "alpha"; "beta" |] in
  (* The drop-down machinery holds its own references on the selected
     item (measured: 6 with a fresh wrapper), so the invariant asserted is
     relative: one wrapper alive adds exactly one reference, and
     collecting it gives that reference back. *)
  let count_with_one_wrapper =
    match Drop_down.get_selected_item dd with
    | None -> fail "items present: get_selected_item answered None"
    | Some item ->
        check string "the selected item is the model's GtkStringObject"
          "GtkStringObject"
          (Gobject.Type.name (Gobject.get_type item));
        Gobject.get_ref_count item
  in
  check bool "the wrapper's own reference is in the count" true
    (count_with_one_wrapper >= 2);
  Gc.full_major ();
  (* Collecting our wrapper must release exactly the one reference the
     stub took, leaving the item alive for the next taker. *)
  (match Drop_down.get_selected_item dd with
  | None -> fail "item vanished after a collection"
  | Some item ->
      check string "still the same type after GC" "GtkStringObject"
        (Gobject.Type.name (Gobject.get_type item));
      check int "one wrapper alive means the same count as before"
        count_with_one_wrapper
        (Gobject.get_ref_count item));
  check_no_criticals "selected-item round trip"

let () =
  run "Refcounted fundamentals"
    [
      ( "GtkExpression ownership",
        [
          test_case "expressions collect without criticals" `Quick
            (require_gtk test_expressions_collect_cleanly);
          test_case "wrapper classifies as KIND_REFCOUNTED" `Quick
            (require_gtk test_expression_wrapper_classifies_as_refcounted);
          test_case "drop-down expression set/get/evaluate/clear" `Quick
            (require_gtk test_borrowed_expression_return_survives_collection);
          test_case "get_selected_item honours its option contract" `Quick
            (require_gtk test_get_selected_item_option_contract);
        ] );
    ]
