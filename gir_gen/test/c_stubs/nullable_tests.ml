(* Nullable Parameter and Return Value Tests *)

open Type_factory

(* ========================================================================= *)
(* Nullable String Parameter Tests *)
(* ========================================================================= *)

let test_nullable_string_param () =
  let meth =
    make_gir_method ~method_name:"set_title"
      ~c_identifier:"gtk_window_set_title" ~return_type:void_type
      ~parameters:[ make_string_param ~param_name:"title" ~nullable:true () ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"nullable string parameter"
      ~c_type:"GtkWindow" ~class_name:"Window" meth
  in
  Alcotest.(check bool)
    "Uses String_option_val for nullable string" true
    (C_validation.handles_nullable_param func "title")

let test_nullable_object_param () =
  let meth =
    make_gir_method ~method_name:"set_parent"
      ~c_identifier:"gtk_widget_set_parent" ~return_type:void_type
      ~parameters:[ make_widget_param ~param_name:"parent" ~nullable:true () ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"nullable object parameter"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  Alcotest.(check bool)
    "uses GtkWidget_val" true
    (C_validation.param_converted_with_val_macro func "arg1" "GtkWidget");
  Alcotest.(check bool)
    "Uses Option_val for nullable object" true
    (C_validation.handles_nullable_param func "parent")

let test_non_nullable_string () =
  let meth =
    make_gir_method ~method_name:"set_label"
      ~c_identifier:"gtk_button_set_label" ~return_type:void_type
      ~parameters:[ make_string_param ~param_name:"label" ~nullable:false () ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"non nullable string"
      ~c_type:"GtkButton" ~class_name:"Button" meth
  in
  Alcotest.(check bool)
    "Does not use nullable handling for non-nullable string" false
    (C_validation.handles_nullable_param func "label")

let test_nullable_return_value () =
  let meth =
    make_gir_method ~method_name:"get_parent"
      ~c_identifier:"gtk_widget_get_parent"
      ~return_type:(make_widget_type ~nullable:true ())
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"nullable return value"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  Alcotest.(check bool)
    "Has return statement for nullable return" true
    (C_ast.has_return_stmt func.C_ast.body);
  Alcotest.(check bool)
    "Uses caml return" true
    (C_validation.has_caml_return func);
  Alcotest.(check bool)
    "uses correct conversion macro" true
    (C_validation.uses_correct_return_macro func "Val_GtkWidget")

let test_multiple_nullable_params () =
  let meth =
    make_gir_method ~method_name:"set_data" ~c_identifier:"gtk_widget_set_data"
      ~return_type:void_type
      ~parameters:
        [
          make_string_param ~param_name:"key" ~nullable:true ();
          make_widget_param ~param_name:"value" ~nullable:true ();
        ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"multiple nullable params"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  Alcotest.(check bool)
    "Handles first nullable param" true
    (C_validation.handles_nullable_param func "key");
  Alcotest.(check bool)
    "Handles second nullable param" true
    (C_validation.handles_nullable_param func "value")

let test_nullable_param_count () =
  let meth =
    make_gir_method ~method_name:"set_title"
      ~c_identifier:"gtk_window_set_title" ~return_type:void_type
      ~parameters:[ make_string_param ~param_name:"title" ~nullable:true () ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"nullable param count"
      ~c_type:"GtkWindow" ~class_name:"Window" meth
  in
  Alcotest.(check int)
    "Has correct parameter count" 2
    (C_ast.get_param_count func)

(* ========================================================================= *)
(* Nullable gpointer returns — gtk_drop_down_get_selected_item's shape:
   the GIR return type is GObject.Object with c:type="gpointer", a pointer
   spelled without the '*'. The pointer test used to miss it, so the stub
   returned a bare custom block (or raised on NULL) where the .mli
   promises an option. *)
(* ========================================================================= *)

let contains code needle =
  let re = Str.regexp_string needle in
  try
    ignore (Str.search_forward re code 0);
    true
  with Not_found -> false

let gpointer_return_code ~nullable =
  let return_type =
    make_return_type ~name:"GObject.Object" ~c_type:(Some "gpointer")
      ~transfer_ownership:Gir_gen_lib.Types.TransferNone ~nullable ()
  in
  let meth =
    make_gir_method ~method_name:"get_selected_item"
      ~c_identifier:"gtk_drop_down_get_selected_item" ~return_type ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method
    ~ctx:(Helpers.create_test_context ()) ~c_type:"GtkDropDown" meth "DropDown"

let test_nullable_gpointer_return_is_option () =
  let code = gpointer_return_code ~nullable:true in
  Alcotest.(check bool)
    "nullable gpointer return goes through Val_option" true
    (contains code "Val_option(result, ml_gobject_val_of_ext)")

let test_non_nullable_gpointer_return_is_bare () =
  let code = gpointer_return_code ~nullable:false in
  Alcotest.(check bool)
    "non-nullable gpointer return stays a bare wrap" true
    (contains code "ml_gobject_val_of_ext(result)");
  Alcotest.(check bool)
    "with no option" false
    (contains code "Val_option")

let test_nullable_gpointer_param_unwraps_option () =
  (* The ml->c mirror of the same blindspot: gtk_expression_evaluate's
     this_ parameter is GObject.Object with c:type="gpointer" and
     nullable="1". The .mli takes an option, so the stub must Option_val —
     reading the Some block as a pointer was a segfault the moment a
     caller passed Some. *)
  let param_type =
    make_gir_type ~name:"GObject.Object" ~c_type:"gpointer" ~nullable:true ()
  in
  let meth =
    make_gir_method ~method_name:"evaluate"
      ~c_identifier:"gtk_expression_evaluate"
      ~return_type:
        (make_gir_type ~name:"gboolean" ~c_type:"gboolean" ())
      ~parameters:[ make_gir_param ~param_name:"this_" ~param_type () ]
      ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method
      ~ctx:(Helpers.create_test_context ()) ~c_type:"GtkExpression" meth
      "Expression"
  in
  Alcotest.(check bool)
    "nullable gpointer in-param unwraps through Option_val" true
    (contains code "Option_val(arg1, GObject_ext_of_val, NULL)")

(* ========================================================================= *)
(* Test Suite *)
(* ========================================================================= *)

let tests =
  [
    Alcotest.test_case "Nullable string parameter" `Quick
      test_nullable_string_param;
    Alcotest.test_case "Nullable gpointer return is an option" `Quick
      test_nullable_gpointer_return_is_option;
    Alcotest.test_case "Non-nullable gpointer return stays bare" `Quick
      test_non_nullable_gpointer_return_is_bare;
    Alcotest.test_case "Nullable gpointer in-param unwraps option" `Quick
      test_nullable_gpointer_param_unwraps_option;
    (* Alcotest.test_case "Nullable object parameter" `Quick *)
    (*   test_nullable_object_param; *)
    Alcotest.test_case "Non-nullable string (no nullable handling)" `Quick
      test_non_nullable_string;
    Alcotest.test_case "Nullable return value" `Quick test_nullable_return_value;
    Alcotest.test_case "Multiple nullable parameters" `Quick
      test_multiple_nullable_params;
    Alcotest.test_case "Nullable parameter count" `Quick
      test_nullable_param_count;
  ]
