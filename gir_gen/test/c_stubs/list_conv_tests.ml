(* GList/GSList Conversion Tests - validates transfer-ownership handling *)

open Gir_gen_lib.Types
open Type_factory

let make_glist_return ?(nullable = false) ?(transfer_ownership = TransferNone)
    () =
  let elem = make_gir_type ~name:"GtkWidget" ~c_type:"GtkWidget*" () in
  let arr = make_gir_array ~array_name:"GLib.List" ~element_type:elem () in
  make_gir_type ~name:"GLib.List" ~c_type:"GList*" ~nullable ~array:arr
    ~transfer_ownership ()

let make_gslist_return ?(nullable = false) ?(transfer_ownership = TransferNone)
    () =
  let elem = make_gir_type ~name:"GtkWidget" ~c_type:"GtkWidget*" () in
  let arr = make_gir_array ~array_name:"GLib.SList" ~element_type:elem () in
  make_gir_type ~name:"GLib.SList" ~c_type:"GSList*" ~nullable ~array:arr
    ~transfer_ownership ()

(* ========================================================================= *)
(* GList Return Transfer Ownership Tests                                      *)
(* ========================================================================= *)

(* transfer-ownership=none: the list belongs to the callee.
   Calling g_list_free would corrupt the callee's internal state. *)
let test_glist_return_transfer_none () =
  let meth =
    make_gir_method ~method_name:"get_windows"
      ~c_identifier:"gtk_application_get_windows"
      ~return_type:(make_glist_return ~transfer_ownership:TransferNone ())
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"GList transfer-none"
      ~c_type:"GtkApplication" ~class_name:"Application" meth
  in
  Alcotest.(check bool)
    "transfer-none GList return must NOT call g_list_free" false
    (C_ast.function_calls_function func "g_list_free")

(* transfer-ownership=container: caller owns the list nodes, not the elements.
   Must call g_list_free to free the list nodes. *)
let test_glist_return_transfer_container () =
  let meth =
    make_gir_method ~method_name:"get_cells"
      ~c_identifier:"gtk_cell_layout_get_cells"
      ~return_type:(make_glist_return ~transfer_ownership:TransferContainer ())
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"GList transfer-container"
      ~c_type:"GtkCellLayout" ~class_name:"CellLayout" meth
  in
  Alcotest.(check bool)
    "transfer-container GList return must call g_list_free" true
    (C_ast.function_calls_function func "g_list_free")

(* transfer-ownership=full: caller owns both list nodes and elements.
   Must call g_list_free; element memory is handled by GObject finalizers. *)
let test_glist_return_transfer_full () =
  let meth =
    make_gir_method ~method_name:"get_items"
      ~c_identifier:"gtk_recent_manager_get_items"
      ~return_type:(make_glist_return ~transfer_ownership:TransferFull ())
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"GList transfer-full"
      ~c_type:"GtkRecentManager" ~class_name:"RecentManager" meth
  in
  Alcotest.(check bool)
    "transfer-full GList return must call g_list_free" true
    (C_ast.function_calls_function func "g_list_free")

(* Same transfer-none check for GSList *)
let test_gslist_return_transfer_none () =
  let meth =
    make_gir_method ~method_name:"get_widgets"
      ~c_identifier:"gtk_size_group_get_widgets"
      ~return_type:(make_gslist_return ~transfer_ownership:TransferNone ())
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"GSList transfer-none"
      ~c_type:"GtkSizeGroup" ~class_name:"SizeGroup" meth
  in
  Alcotest.(check bool)
    "transfer-none GSList return must NOT call g_slist_free" false
    (C_ast.function_calls_function func "g_slist_free")

(* ========================================================================= *)
(* GList/GSList in-parameter cleanup tests                                    *)
(*                                                                            *)
(* Regression for the latent method-path bug where in-param GList cleanup    *)
(* hardcoded g_list_free/g_list_foreach even for GSList parameters. The shared*)
(* [C_stub_list_conv.cleanup_for_in_param] now dispatches on list_kind, so a  *)
(* GSList in-param must emit g_slist_free/g_slist_foreach.                    *)
(* ========================================================================= *)

let make_list_in_param ~list_name ~transfer () =
  let elem = make_gir_type ~name:"GtkWidget" ~c_type:"GtkWidget*" () in
  let arr = make_gir_array ~array_name:list_name ~element_type:elem () in
  let c_type =
    if String.equal list_name "GLib.SList" then "GSList*" else "GList*"
  in
  let ty =
    make_gir_type ~name:list_name ~c_type ~array:arr
      ~transfer_ownership:transfer ()
  in
  make_gir_param ~param_name:"items" ~param_type:ty ()

let void_return () = make_gir_type ~name:"none" ~c_type:"void" ()

(* GSList transfer-none in-param: caller frees the list nodes with
   g_slist_free, never g_list_free. *)
let test_gslist_in_param_transfer_none () =
  let meth =
    make_gir_method ~method_name:"set_widgets"
      ~c_identifier:"gtk_size_group_set_widgets" ~return_type:(void_return ())
      ~parameters:
        [ make_list_in_param ~transfer:TransferNone ~list_name:"GLib.SList" () ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"GSList in-param none"
      ~c_type:"GtkSizeGroup" ~class_name:"SizeGroup" meth
  in
  Alcotest.(check bool)
    "GSList transfer-none in-param must call g_slist_free" true
    (C_ast.function_calls_function func "g_slist_free");
  Alcotest.(check bool)
    "GSList transfer-none in-param must NOT call g_list_free" false
    (C_ast.function_calls_function func "g_list_free")

(* GSList transfer-full in-param: caller frees nodes AND unrefs elements, all
   with the GSList variants. *)
let test_gslist_in_param_transfer_full () =
  let meth =
    make_gir_method ~method_name:"set_items"
      ~c_identifier:"gtk_recent_chooser_set_items" ~return_type:(void_return ())
      ~parameters:
        [ make_list_in_param ~transfer:TransferFull ~list_name:"GLib.SList" () ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"GSList in-param full"
      ~c_type:"GtkRecentChooser" ~class_name:"RecentChooser" meth
  in
  Alcotest.(check bool)
    "GSList transfer-full in-param must call g_slist_free" true
    (C_ast.function_calls_function func "g_slist_free");
  Alcotest.(check bool)
    "GSList transfer-full in-param must call g_slist_foreach" true
    (C_ast.function_calls_function func "g_slist_foreach");
  Alcotest.(check bool)
    "GSList transfer-full in-param must NOT call g_list_free" false
    (C_ast.function_calls_function func "g_list_free");
  Alcotest.(check bool)
    "GSList transfer-full in-param must NOT call g_list_foreach" false
    (C_ast.function_calls_function func "g_list_foreach")

(* GList transfer-full in-param: lock the GList behaviour (g_list_free +
   g_list_foreach) so the GSList fix does not regress GList. *)
let test_glist_in_param_transfer_full () =
  let meth =
    make_gir_method ~method_name:"add_items"
      ~c_identifier:"gtk_recent_manager_add_items" ~return_type:(void_return ())
      ~parameters:
        [ make_list_in_param ~transfer:TransferFull ~list_name:"GLib.List" () ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"GList in-param full"
      ~c_type:"GtkRecentManager" ~class_name:"RecentManager" meth
  in
  Alcotest.(check bool)
    "GList transfer-full in-param must call g_list_free" true
    (C_ast.function_calls_function func "g_list_free");
  Alcotest.(check bool)
    "GList transfer-full in-param must call g_list_foreach" true
    (C_ast.function_calls_function func "g_list_foreach");
  Alcotest.(check bool)
    "GList transfer-full in-param must NOT call g_slist_free" false
    (C_ast.function_calls_function func "g_slist_free")

(* ========================================================================= *)
(* (return-aliases-instance), end to end from the gir_method                  *)
(*                                                                            *)
(* pango_glyph_item_apply_attrs returns a transfer-full GSList whose elements *)
(* are value-like boxed records, so the generator frees each one beside the   *)
(* list nodes -- and one of them is the pointer the instance's own OCaml      *)
(* wrapper still owns and g_boxed_frees on collection. This pins the whole    *)
(* path: gir_method.return_aliases_instance -> handle_list_return ->          *)
(* generate_list_cleanup.                                                     *)
(* ========================================================================= *)

let glyph_item_ctx () =
  let ctx = Helpers.create_test_context () in
  let glyph_item : gir_record =
    {
      record_name = "GlyphItem";
      c_type = "PangoGlyphItem";
      glib_type_name = Some "PangoGlyphItem";
      glib_get_type = Some "pango_glyph_item_get_type";
      introspectable = true;
      opaque = false;
      disguised = false;
      c_symbol_prefix = None;
      is_gtype_struct_for = None;
      fields = [];
      constructors = [];
      methods = [];
      functions = [];
      record_doc = None;
      version = None;
      os = None;
    }
  in
  { ctx with records = glyph_item :: ctx.records }

let apply_attrs_method ~return_aliases_instance =
  let elem = make_gir_type ~name:"GlyphItem" ~c_type:"PangoGlyphItem*" () in
  let arr = make_gir_array ~array_name:"GLib.SList" ~element_type:elem () in
  let ret =
    make_gir_type ~name:"GLib.SList" ~c_type:"GSList*" ~array:arr
      ~transfer_ownership:TransferFull ()
  in
  make_gir_method ~method_name:"apply_attrs"
    ~c_identifier:"pango_glyph_item_apply_attrs" ~return_type:ret
    ~return_aliases_instance ()

(* The element free lives inside a compound `{ GSList* _l; for (...) ... }`
   block, which C_ast.function_calls_function does not descend into, so these
   two read the emitted C directly. *)
let apply_attrs_code ~return_aliases_instance =
  Gir_gen_lib.Generate.C_stub_method.generate_c_method
    ~ctx:(glyph_item_ctx ()) ~c_type:"PangoGlyphItem"
    (apply_attrs_method ~return_aliases_instance)
    "GlyphItem"

let contains code needle =
  let n = String.length needle and h = String.length code in
  let rec go i = i + n <= h && (String.sub code i n = needle || go (i + 1)) in
  go 0

let test_boxed_list_return_frees_elements_by_default () =
  let code = apply_attrs_code ~return_aliases_instance:false in
  Alcotest.(check bool)
    "transfer-full boxed list frees each element" true
    (contains code "g_boxed_free(pango_glyph_item_get_type()")

let test_aliasing_instance_suppresses_the_element_free () =
  let code = apply_attrs_code ~return_aliases_instance:true in
  Alcotest.(check bool)
    "no g_boxed_free when the elements alias the instance parameter" false
    (contains code "g_boxed_free");
  Alcotest.(check bool)
    "the list nodes are still freed" true
    (contains code "g_slist_free(c_result)");
  Alcotest.(check bool)
    "the wrapper still copies each element into its own record" true
    (contains code "Val_PangoGlyphItem")

let tests =
  [
    Alcotest.test_case "GList return transfer-none: no g_list_free" `Quick
      test_glist_return_transfer_none;
    Alcotest.test_case "GList return transfer-container: calls g_list_free"
      `Quick test_glist_return_transfer_container;
    Alcotest.test_case "GList return transfer-full: calls g_list_free" `Quick
      test_glist_return_transfer_full;
    Alcotest.test_case "GSList return transfer-none: no g_slist_free" `Quick
      test_gslist_return_transfer_none;
    Alcotest.test_case "GSList in-param transfer-none: g_slist_free" `Quick
      test_gslist_in_param_transfer_none;
    Alcotest.test_case "GSList in-param transfer-full: g_slist_foreach" `Quick
      test_gslist_in_param_transfer_full;
    Alcotest.test_case "GList in-param transfer-full: g_list_foreach" `Quick
      test_glist_in_param_transfer_full;
    Alcotest.test_case "boxed list return frees elements by default" `Quick
      test_boxed_list_return_frees_elements_by_default;
    Alcotest.test_case
      "return-aliases-instance suppresses the element free" `Quick
      test_aliasing_instance_suppresses_the_element_free;
  ]
