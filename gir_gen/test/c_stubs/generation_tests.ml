(* C Stub Generation Tests - validates generated C code using lightweight parser *)

open Printf
open Type_factory
open C_validation

(* ========================================================================= *)
(* Lightweight Parser Helper Functions *)
(* ========================================================================= *)

(* Parse C code string and return our AST *)
let parse_c_string c_code = C_parser.parse_c_code c_code

(* ========================================================================= *)
(* Header Guard Parsing for AST-Based Validation *)
(* ========================================================================= *)

type header_guard = {
  guard_name : string;
  has_ifndef : bool;
  has_define : bool;
  has_endif : bool;
}

(* Extract header guard directives from header content using line-by-line parsing *)
let parse_header_guards header_content =
  let lines = String.split_on_char '\n' header_content in
  let rec extract_directives acc = function
    | [] -> acc
    | line :: rest ->
        let stripped = String.trim line in
        (* Match #ifndef _<name>_ *)
        if String.starts_with ~prefix:"#ifndef " stripped then
          let name =
            String.sub stripped 8 (String.length stripped - 8) |> String.trim
          in
          extract_directives
            ({
               guard_name = name;
               has_ifndef = true;
               has_define = false;
               has_endif = false;
             }
            :: acc)
            rest (* Match #define _<name>_ *)
        else if String.starts_with ~prefix:"#define " stripped then
          let name =
            String.sub stripped 8 (String.length stripped - 8) |> String.trim
          in
          (* Find and update matching guard *)
          let updated =
            List.map
              (fun g ->
                if g.guard_name = name then { g with has_define = true } else g)
              acc
          in
          extract_directives updated rest (* Match #endif with comment *)
        else if String.starts_with ~prefix:"#endif" stripped then
          (* Extract guard name from comment if present: #endif /* _name_ */ *)
          let guard_name =
            try
              let comment_start = String.index stripped '/' in
              let start = comment_start + 3 in
              let finish = String.index_from stripped start '*' - 1 in
              String.sub stripped start (finish - start) |> String.trim
            with Not_found -> ""
          in
          if guard_name <> "" then
            let updated =
              List.map
                (fun g ->
                  if g.guard_name = guard_name then { g with has_endif = true }
                  else g)
                acc
            in
            extract_directives updated rest
          else extract_directives acc rest
        else extract_directives acc rest
  in
  extract_directives [] lines

(* Find a header guard by name pattern *)
let find_header_guard guards suffix =
  List.find_opt (fun g -> String.ends_with ~suffix g.guard_name) guards

(* Check if header contains old naming pattern *)
let contains_old_naming header_content =
  let guards = parse_header_guards header_content in
  List.exists
    (fun g ->
      String.ends_with ~suffix:"_generated_forward_decls_h_" g.guard_name
      || String.ends_with ~suffix:"_generated_forward_decls_h" g.guard_name)
    guards

(* Find a function by name *)
let find_function functions name = C_ast.find_function functions name

(* Check if a function exists *)
let assert_function_exists functions name =
  if Option.is_none (find_function functions name) then
    let available = List.map (fun f -> f.C_ast.name) functions in
    Alcotest.fail
      (sprintf "Function '%s' not found. Available: %s" name
         (String.concat ", " available))

(* Get function name *)
let get_function_name f = f.C_ast.name

(* Count parameters *)
let count_function_params f = C_ast.get_param_count f

(* Check if function has return statement *)
let has_return_statement f = C_ast.has_return_stmt f.C_ast.body

(* ========================================================================= *)
(* Test Context Setup *)
(* ========================================================================= *)

(* Use the shared helper from Helpers module *)
let create_test_context = Helpers.create_test_context

(* ========================================================================= *)
(* Constructor Generation Tests *)
(* ========================================================================= *)

let test_simple_constructor () =
  let ctx = create_test_context () in
  let ctor =
    make_gir_constructor ~ctor_name:"new" ~c_identifier:"gtk_button_new" ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
      ~c_type:"GtkButton" ~class_name:"Button" ctor
  in

  (* Parse the generated C code *)
  let functions = parse_c_string c_code in

  (* Should have exactly one function *)
  Alcotest.(check int) "Should generate one function" 1 (List.length functions);

  (* Function should be named ml_gtk_button_new *)
  assert_function_exists functions "ml_gtk_button_new";

  (* Function should have a return statement *)
  let func = Option.get (find_function functions "ml_gtk_button_new") in
  Alcotest.(check bool)
    "Should have return statement" true
    (has_return_statement func)

let test_constructor_with_params () =
  let ctx = create_test_context () in
  let ctor =
    make_gir_constructor ~ctor_name:"new_with_label"
      ~c_identifier:"gtk_button_new_with_label"
      ~ctor_parameters:[ make_string_param ~param_name:"label" () ]
      ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
      ~c_type:"GtkButton" ~class_name:"Button" ctor
  in

  let functions = parse_c_string c_code in

  assert_function_exists functions "ml_gtk_button_new_with_label";

  let func =
    Option.get (find_function functions "ml_gtk_button_new_with_label")
  in
  let param_count = count_function_params func in

  (* Should have 1 parameter (label) *)
  Alcotest.(check int) "Should have 1 parameter" 1 param_count

let test_constructor_many_params () =
  let ctx = create_test_context () in

  (* Create constructor with 6 parameters to trigger bytecode/native split *)
  let params =
    List.init 6 (fun i ->
        make_int_param ~param_name:(sprintf "arg%d" (i + 1)) ())
  in

  let ctor =
    make_gir_constructor ~ctor_name:"new_complex"
      ~c_identifier:"gtk_widget_new_complex" ~ctor_parameters:params ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
      ~c_type:"GtkWidget" ~class_name:"Widget" ctor
  in

  let functions = parse_c_string c_code in

  (* Should generate 2 functions: _native and _bytecode *)
  Alcotest.(check int)
    "Should generate 2 functions (native + bytecode)" 2 (List.length functions);

  assert_function_exists functions "ml_gtk_widget_new_complex_native";
  assert_function_exists functions "ml_gtk_widget_new_complex_bytecode"

(* ========================================================================= *)
(* Method Generation Tests *)
(* ========================================================================= *)

let test_simple_method () =
  let meth =
    make_gir_method ~method_name:"set_label"
      ~c_identifier:"gtk_button_set_label" ~return_type:void_type
      ~parameters:[ make_string_param ~param_name:"label" () ]
      ()
  in

  let func =
    Helpers.generate_and_find_c_method ~c_type:"GtkButton" ~class_name:"Button"
      meth
  in
  let param_count = count_function_params func in

  (* Should have 2 parameters: self + label *)
  Alcotest.(check int) "Should have 2 parameters (self + label)" 2 param_count

let test_method_with_return_value () =
  let meth =
    make_gir_method ~method_name:"get_label"
      ~c_identifier:"gtk_button_get_label" ~return_type:utf8_type ()
  in

  let func =
    Helpers.generate_and_find_c_method ~c_type:"GtkButton" ~class_name:"Button"
      meth
  in

  (* Should have a return statement *)
  Alcotest.(check bool)
    "Should have return statement" true
    (has_return_statement func)

let test_method_many_params () =
  let ctx = create_test_context () in

  (* Create method with 6 parameters to trigger bytecode/native split *)
  (* Note: methods have implicit 'self' parameter, so 6 in-parameters = 7 total *)
  let params =
    List.init 6 (fun i ->
        make_int_param ~param_name:(sprintf "arg%d" (i + 1)) ())
  in

  let meth =
    make_gir_method ~method_name:"process_many"
      ~c_identifier:"gtk_widget_process_many" ~return_type:void_type
      ~parameters:params ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  let functions = parse_c_string c_code in

  (* Should generate 2 functions: _native and _bytecode *)
  Alcotest.(check int)
    "Should generate 2 functions (native + bytecode)" 2 (List.length functions);

  assert_function_exists functions "ml_gtk_widget_process_many_native";
  assert_function_exists functions "ml_gtk_widget_process_many_bytecode"

let test_method_camlxparam_chunking () =
  let ctx = create_test_context () in

  (* Create method with 11 parameters to test CAMLxparam chunking *)
  (* OCaml runtime only has CAMLparam0-5 and CAMLxparam0-5, so 11 params need chunking *)
  (* With self, that's 12 total params: CAMLparam5 + CAMLxparam5 + CAMLxparam2 *)
  let params =
    List.init 11 (fun i ->
        make_int_param ~param_name:(sprintf "arg%d" (i + 1)) ())
  in

  let meth =
    make_gir_method ~method_name:"process_eleven"
      ~c_identifier:"gtk_widget_process_eleven" ~return_type:void_type
      ~parameters:params ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  let functions = parse_c_string c_code in

  (* Should generate 2 functions: _native and _bytecode *)
  Alcotest.(check int)
    "Should generate 2 functions (native + bytecode)" 2 (List.length functions);

  assert_function_exists functions "ml_gtk_widget_process_eleven_native";
  assert_function_exists functions "ml_gtk_widget_process_eleven_bytecode";

  (* Verify CAMLxparam chunking - should NOT contain CAMLxparam6 or higher *)
  let has_high_camlxparam = c_code_has_camlxparam_n_or_higher c_code 6 in
  Alcotest.(check bool)
    "Should NOT contain CAMLxparam6 or higher" false has_high_camlxparam;

  (* Verify correct chunking: CAMLparam5 + CAMLxparam5 + CAMLxparam2 *)
  (* For 12 params (self + 11): first 5 go in CAMLparam5, next 5 in CAMLxparam5, last 2 in CAMLxparam2 *)
  Alcotest.(check bool)
    "Contains CAMLparam5" true
    (c_code_has_caml_param c_code "CAMLparam5");
  Alcotest.(check bool)
    "Contains CAMLxparam5" true
    (c_code_has_caml_param c_code "CAMLxparam5");
  Alcotest.(check bool)
    "Contains CAMLxparam2" true
    (c_code_has_caml_param c_code "CAMLxparam2")

(* ========================================================================= *)
(* Type Validation Tests *)
(* ========================================================================= *)

let test_constructor_type_conversion () =
  let ctx = create_test_context () in
  let ctor =
    make_gir_constructor ~ctor_name:"new" ~c_identifier:"gtk_button_new" ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
      ~c_type:"GtkButton" ~class_name:"Button" ctor
  in

  let functions = parse_c_string c_code in
  let func = Option.get (find_function functions "ml_gtk_button_new") in

  (* Should use Val_GtkButton macro for return conversion *)
  Alcotest.(check bool)
    "Uses correct return conversion macro" true
    (C_validation.validates_gtk_constructor func "GtkButton")

let test_method_calls_c_function () =
  let meth =
    make_gir_method ~method_name:"set_label"
      ~c_identifier:"gtk_button_set_label" ~return_type:void_type
      ~parameters:[ make_string_param ~param_name:"label" () ]
      ()
  in

  let func =
    Helpers.generate_and_find_c_method ~c_type:"GtkButton" ~class_name:"Button"
      meth
  in

  (* Should call gtk_button_set_label *)
  Alcotest.(check bool)
    "Calls underlying C function" true
    (C_validation.calls_c_function func "gtk_button_set_label")

let test_variable_declarations () =
  let ctx = create_test_context () in
  let ctor =
    make_gir_constructor ~ctor_name:"new" ~c_identifier:"gtk_button_new" ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
      ~c_type:"GtkButton" ~class_name:"Button" ctor
  in

  let functions = parse_c_string c_code in
  let func = Option.get (find_function functions "ml_gtk_button_new") in

  (* Extract variable declarations *)
  let var_decls = C_ast.get_var_decls func in

  (* Should declare 'obj' variable of type GtkButton* *)
  Alcotest.(check bool)
    "Declares obj variable" true
    (List.exists
       (fun (name, var_type, _) ->
         name = "obj" && String.starts_with ~prefix:"GtkButton" var_type)
       var_decls)

let test_parameter_flow_to_return () =
  let ctx = create_test_context () in
  let ctor =
    make_gir_constructor ~ctor_name:"new" ~c_identifier:"gtk_button_new" ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
      ~c_type:"GtkButton" ~class_name:"Button" ctor
  in

  let functions = parse_c_string c_code in
  let func = Option.get (find_function functions "ml_gtk_button_new") in

  (* Check that 'obj' variable flows to return value *)
  let type_info = C_ast.extract_type_info func in
  Helpers.expect_some "No return expression found" type_info.return_expr
  @@ fun expr ->
  (* The return should involve 'obj' *)
  Alcotest.(check bool)
    "Return expression uses obj variable" true
    (C_ast.expr_uses_var expr "obj")

let test_bytecode_calls_native () =
  let ctx = create_test_context () in

  let params =
    List.init 6 (fun i ->
        make_int_param ~param_name:(sprintf "arg%d" (i + 1)) ())
  in

  let ctor =
    make_gir_constructor ~ctor_name:"new_complex"
      ~c_identifier:"gtk_widget_new_complex" ~ctor_parameters:params ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
      ~c_type:"GtkWidget" ~class_name:"Widget" ctor
  in

  let functions = parse_c_string c_code in

  (* Verify bytecode/native pair is correct *)
  Alcotest.(check bool)
    "Bytecode/native pair properly structured" true
    (C_validation.validates_bytecode_native_pair functions
       "ml_gtk_widget_new_complex")

(* ========================================================================= *)
(* Record Type Tests *)
(* ========================================================================= *)

let test_non_opaque_record_return () =
  let ctx = Helpers.create_test_context () in

  (* Add a non-opaque record to the context *)
  let test_record =
    make_gir_record ~record_name:"TestRecord" ~c_type:"GtkTestRecord"
      ~glib_type_name:"GtkTestRecord" ~glib_get_type:"gtk_test_record_get_type"
      ~opaque:false ~disguised:false
      ~fields:
        [ make_gir_record_field ~field_name:"width" ~field_type:gint_type () ]
      ()
  in

  let ctx = { ctx with records = [ test_record ] } in

  let return_type =
    make_gir_type ~name:"TestRecord" ~c_type:"GtkTestRecord*" ()
  in
  let meth =
    make_gir_method ~method_name:"get_record"
      ~c_identifier:"gtk_widget_get_record" ~return_type ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  Helpers.log_generated_c_code "non-opaque record return" c_code;

  let functions = parse_c_string c_code in
  let func = Option.get (find_function functions "ml_gtk_widget_get_record") in

  (* Should use Val_GtkTestRecord for return conversion *)
  Alcotest.(check bool)
    "Uses Val_GtkTestRecord conversion" true
    (C_validation.validates_gtk_constructor func "GtkTestRecord")

let test_non_opaque_record_parameter () =
  let ctx = Helpers.create_test_context () in

  let test_record =
    make_gir_record ~record_name:"TestRecord" ~c_type:"GtkTestRecord"
      ~glib_type_name:"GtkTestRecord" ~glib_get_type:"gtk_test_record_get_type"
      ~opaque:false ~disguised:false
      ~fields:
        [ make_gir_record_field ~field_name:"width" ~field_type:gint_type () ]
      ()
  in

  let ctx = { ctx with records = [ test_record ] } in

  let record_param_type =
    make_gir_type ~name:"TestRecord" ~c_type:"GtkTestRecord*" ()
  in
  let meth =
    make_gir_method ~method_name:"set_record"
      ~c_identifier:"gtk_widget_set_record" ~return_type:void_type
      ~parameters:
        [ make_gir_param ~param_name:"record" ~param_type:record_param_type () ]
      ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  Helpers.log_generated_c_code "non-opaque record parameter" c_code;

  let functions = parse_c_string c_code in
  let func = Option.get (find_function functions "ml_gtk_widget_set_record") in

  (* Should have 2 params: self + record *)
  Alcotest.(check int) "Has 2 parameters" 2 (C_ast.get_param_count func);

  (* Should call the C function *)
  Alcotest.(check bool)
    "Calls C function" true
    (C_validation.calls_c_function func "gtk_widget_set_record")

let test_opaque_record_return () =
  let ctx = Helpers.create_test_context () in

  (* Add an opaque record to the context *)
  let opaque_record =
    make_gir_record ~record_name:"OpaqueRec" ~c_type:"GtkOpaqueRec" ~opaque:true
      ~disguised:true ()
  in

  let ctx = { ctx with records = [ opaque_record ] } in

  let return_type =
    make_gir_type ~name:"OpaqueRec" ~c_type:"GtkOpaqueRec*" ()
  in
  let meth =
    make_gir_method ~method_name:"get_opaque"
      ~c_identifier:"gtk_widget_get_opaque" ~return_type ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  Helpers.log_generated_c_code "opaque record return" c_code;

  let functions = parse_c_string c_code in
  let func = Option.get (find_function functions "ml_gtk_widget_get_opaque") in

  (* Should use Val_GtkOpaqueRec for return conversion *)
  Alcotest.(check bool)
    "Uses Val_GtkOpaqueRec conversion" true
    (C_validation.validates_gtk_constructor func "GtkOpaqueRec")

let test_opaque_record_parameter () =
  let ctx = Helpers.create_test_context () in

  let opaque_record =
    make_gir_record ~record_name:"OpaqueRec" ~c_type:"GtkOpaqueRec" ~opaque:true
      ~disguised:true ()
  in

  let ctx = { ctx with records = [ opaque_record ] } in

  let opaque_param_type =
    make_gir_type ~name:"OpaqueRec" ~c_type:"GtkOpaqueRec*" ()
  in
  let meth =
    make_gir_method ~method_name:"set_opaque"
      ~c_identifier:"gtk_widget_set_opaque" ~return_type:void_type
      ~parameters:
        [ make_gir_param ~param_name:"opaque" ~param_type:opaque_param_type () ]
      ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  Helpers.log_generated_c_code "opaque record parameter" c_code;

  let functions = parse_c_string c_code in
  let func = Option.get (find_function functions "ml_gtk_widget_set_opaque") in

  (* Should have 2 params: self + opaque *)
  Alcotest.(check int) "Has 2 parameters" 2 (C_ast.get_param_count func);

  (* Should call the C function *)
  Alcotest.(check bool)
    "Calls C function" true
    (C_validation.calls_c_function func "gtk_widget_set_opaque")

let test_nullable_record_return () =
  let ctx = Helpers.create_test_context () in

  let test_record =
    make_gir_record ~record_name:"TestRecord" ~c_type:"GtkTestRecord"
      ~glib_type_name:"GtkTestRecord" ~glib_get_type:"gtk_test_record_get_type"
      ~opaque:false ~disguised:false
      ~fields:
        [ make_gir_record_field ~field_name:"width" ~field_type:gint_type () ]
      ()
  in

  let ctx = { ctx with records = [ test_record ] } in

  let return_type =
    make_gir_type ~name:"TestRecord" ~c_type:"GtkTestRecord*" ~nullable:true ()
  in
  let meth =
    make_gir_method ~method_name:"get_nullable_record"
      ~c_identifier:"gtk_widget_get_nullable_record" ~return_type ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  Helpers.log_generated_c_code "nullable record return" c_code;

  let functions = parse_c_string c_code in
  let func =
    Option.get (find_function functions "ml_gtk_widget_get_nullable_record")
  in

  (* Should have return statement *)
  Alcotest.(check bool)
    "Has return statement" true
    (C_ast.has_return_stmt func.C_ast.body)

let test_nullable_record_parameter () =
  let ctx = Helpers.create_test_context () in

  let test_record =
    make_gir_record ~record_name:"TestRecord" ~c_type:"GtkTestRecord"
      ~glib_type_name:"GtkTestRecord" ~glib_get_type:"gtk_test_record_get_type"
      ~opaque:false ~disguised:false
      ~fields:
        [ make_gir_record_field ~field_name:"width" ~field_type:gint_type () ]
      ()
  in

  let ctx = { ctx with records = [ test_record ] } in

  let record_param_type =
    make_gir_type ~name:"TestRecord" ~c_type:"GtkTestRecord*" ~nullable:true ()
  in
  let meth =
    make_gir_method ~method_name:"set_nullable_record"
      ~c_identifier:"gtk_widget_set_nullable_record" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"record" ~param_type:record_param_type
            ~nullable:true ();
        ]
      ()
  in

  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in

  Helpers.log_generated_c_code "nullable record parameter" c_code;

  let functions = parse_c_string c_code in
  let func =
    Option.get (find_function functions "ml_gtk_widget_set_nullable_record")
  in

  (* Should have 2 params: self + record *)
  Alcotest.(check int) "Has 2 parameters" 2 (C_ast.get_param_count func);

  (* Should call the C function *)
  Alcotest.(check bool)
    "Calls C function" true
    (C_validation.calls_c_function func "gtk_widget_set_nullable_record")

(* ========================================================================= *)
(* Header File Naming Tests (Stage 1: Phase 2) *)
(* ========================================================================= *)

let test_header_file_naming () =
  let ctx = create_test_context () in
  let ns_name =
    String.lowercase_ascii ctx.Gir_gen_lib.Types.namespace.namespace_name
  in
  let header_content =
    Gir_gen_lib.Generate.C_stubs.generate_decls_header ~ctx ~classes:ctx.classes
      ~gtk_enums:[] ~gtk_bitfields:[] ~records:[] ~interfaces:[] ()
  in

  (* Parse header guards using AST-based validation *)
  let guards = parse_header_guards header_content in
  let expected_suffix = "_decls_h_" in

  (* Find the guard for this namespace *)
  let guard_opt = find_header_guard guards expected_suffix in

  (* Verify header guard exists with correct structure *)
  ( Helpers.expect_some
      (sprintf "Header guard with suffix '%s' not found" expected_suffix)
      guard_opt
  @@ fun guard ->
    (* Verify guard name format: _<ns>_decls_h_ *)
    let expected_guard_name = sprintf "_%s_decls_h_" ns_name in
    Alcotest.(check string)
      "Header guard name uses _ns_decls_h_ format" expected_guard_name
      guard.guard_name;

    (* Verify guard has all required directives *)
    Alcotest.(check bool) "Header has #ifndef" true guard.has_ifndef;
    Alcotest.(check bool) "Header has #define" true guard.has_define;
    Alcotest.(check bool) "Header has #endif" true guard.has_endif );

  (* Verify old naming pattern is NOT used *)
  Alcotest.(check bool)
    "Old header guard naming not used" false
    (contains_old_naming header_content)

let test_header_guard_format () =
  let ctx = create_test_context () in
  let ns_name = ctx.Gir_gen_lib.Types.namespace.namespace_name in
  let ns_lower = String.lowercase_ascii ns_name in

  let header_content =
    Gir_gen_lib.Generate.C_stubs.generate_decls_header ~ctx ~classes:ctx.classes
      ~gtk_enums:[] ~gtk_bitfields:[] ~records:[] ~interfaces:[] ()
  in

  (* Parse header guards using AST-based validation *)
  let guards = parse_header_guards header_content in
  let expected_guard_name = sprintf "_%s_decls_h_" ns_lower in

  (* Find the guard matching expected pattern *)
  let guard_opt =
    List.find_opt (fun g -> g.guard_name = expected_guard_name) guards
  in

  Helpers.expect_some
    (sprintf "Header guard '%s' not found" expected_guard_name)
    guard_opt
  @@ fun guard ->
  (* Verify guard has complete structure *)
  Alcotest.(check bool) "Header guard has #ifndef" true guard.has_ifndef;
  Alcotest.(check bool) "Header guard has #define" true guard.has_define;
  Alcotest.(check bool) "Header guard has #endif" true guard.has_endif

(* Transfer-none boxed record return emits g_boxed_copy to take ownership.
   Without this, the finalizer calls g_boxed_free on a borrowed pointer. *)
let test_boxed_record_transfer_none_emits_g_boxed_copy () =
  let ctx = Helpers.create_test_context () in
  let test_record =
    make_gir_record ~record_name:"TestRecord" ~c_type:"GtkTestRecord"
      ~glib_get_type:"gtk_test_record_get_type" ~opaque:true ()
  in
  let ctx = { ctx with records = [ test_record ] } in
  let return_type =
    make_gir_type ~name:"TestRecord" ~c_type:"GtkTestRecord*"
      ~transfer_ownership:TransferNone ()
  in
  let meth =
    make_gir_method ~method_name:"get_record"
      ~c_identifier:"gtk_widget_get_record" ~return_type ()
  in
  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in
  Helpers.log_generated_c_code "boxed record transfer-none" c_code;
  Alcotest.(check bool)
    "Transfer-none boxed record emits g_boxed_copy" true
    (Helpers.string_contains c_code "g_boxed_copy")

let test_boxed_record_transfer_full_no_g_boxed_copy () =
  let ctx = Helpers.create_test_context () in
  let test_record =
    make_gir_record ~record_name:"TestRecord" ~c_type:"GtkTestRecord"
      ~glib_get_type:"gtk_test_record_get_type" ~opaque:true ()
  in
  let ctx = { ctx with records = [ test_record ] } in
  let return_type =
    make_gir_type ~name:"TestRecord" ~c_type:"GtkTestRecord*"
      ~transfer_ownership:TransferFull ()
  in
  let meth =
    make_gir_method ~method_name:"get_record"
      ~c_identifier:"gtk_widget_get_record" ~return_type ()
  in
  let c_code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in
  Helpers.log_generated_c_code "boxed record transfer-full" c_code;
  Alcotest.(check bool)
    "Transfer-full boxed record does not emit g_boxed_copy" false
    (Helpers.string_contains c_code "g_boxed_copy")

(* ========================================================================= *)
(* Constructor return-transfer ref_sink gating (score-library-eqr) *)
(* ========================================================================= *)

let contains code needle =
  let re = Str.regexp_string needle in
  try
    ignore (Str.search_forward re code 0);
    true
  with Not_found -> false

(* Only GInitiallyUnowned-derived classes have floating references, so only
   they sink — the ancestry, not the GIR transfer annotation, decides.
   [?parent] shadows the shared context's Widget (parent = None) with one
   whose parentage the test controls; the real GtkWidget's parent IS
   GObject.InitiallyUnowned. *)
let ctor_code ?parent ~transfer () =
  let ctx = create_test_context () in
  let widget =
    Type_factory.make_gir_class ~class_name:"Widget" ~c_type:"GtkWidget"
      ?parent ()
  in
  let ctx =
    {
      ctx with
      Gir_gen_lib.Types.classes = widget :: ctx.Gir_gen_lib.Types.classes;
    }
  in
  let ctor =
    make_gir_constructor ~ctor_name:"new" ~c_identifier:"gtk_widget_new"
      ~ctor_return_transfer:transfer ()
  in
  Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
    ~c_type:"GtkWidget" ~class_name:"Widget" ctor

let test_ctor_transfer_none_ref_sinks () =
  Alcotest.(check bool)
    "transfer-none constructor of a GInitiallyUnowned class sinks the \
     floating ref"
    true
    (contains
       (ctor_code ~parent:"GObject.InitiallyUnowned"
          ~transfer:Gir_gen_lib.Types.TransferNone ())
       "g_object_ref_sink")

let test_ctor_transfer_floating_ref_sinks () =
  Alcotest.(check bool)
    "floating constructor of a GInitiallyUnowned class sinks the floating \
     ref"
    true
    (contains
       (ctor_code ~parent:"GObject.InitiallyUnowned"
          ~transfer:Gir_gen_lib.Types.TransferFloating ())
       "g_object_ref_sink")

let test_ctor_transfer_full_no_ref_sink () =
  Alcotest.(check bool)
    "transfer-full GObject constructor must NOT ref_sink (owned return; a \
     sink would leak)"
    false
    (contains
       (ctor_code ~parent:"GObject.InitiallyUnowned"
          ~transfer:Gir_gen_lib.Types.TransferFull ())
       "g_object_ref_sink")

let test_ctor_non_initially_unowned_never_sinks () =
  (* A transfer-none annotation on a plain-GObject constructor is a GIR
     annotation bug — the return is a new, owned, non-floating reference.
     Sinking it added a second reference nothing ever drops (the 9 stray
     sinks, most in dead files). The ancestry rule adopts it instead. *)
  Alcotest.(check bool)
    "transfer-none constructor of a plain GObject class does not sink" false
    (contains
       (ctor_code ~parent:"GObject.Object"
          ~transfer:Gir_gen_lib.Types.TransferNone ())
       "g_object_ref_sink")

(* score-library-eqr follow-up: a transfer-full GObject IN-parameter is
   consumed by the callee (gtk_widget_add_controller's `controller`), while
   the OCaml wrapper's finalizer keeps dropping its own reference — the
   stub must hand the callee a NEW ref. *)
let method_code_with_widget_param ~transfer =
  let ctx = create_test_context () in
  let param_type =
    make_gir_type ~name:"Widget" ~c_type:"GtkWidget*"
      ~transfer_ownership:transfer ()
  in
  let meth =
    make_gir_method ~method_name:"add_controller"
      ~c_identifier:"gtk_widget_add_controller"
      ~return_type:(make_gir_type ~name:"none" ~c_type:"void" ())
      ~parameters:[ make_gir_param ~param_name:"controller" ~param_type () ]
      ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
    ~c_type:"GtkWidget" meth "Widget"

let test_transfer_full_gobject_param_gets_own_ref () =
  Alcotest.(check bool)
    "transfer-full GObject param is g_object_ref'd for the callee" true
    (contains
       (method_code_with_widget_param ~transfer:Gir_gen_lib.Types.TransferFull)
       "g_object_ref(GtkWidget_val(")

let test_transfer_none_gobject_param_passed_plainly () =
  Alcotest.(check bool)
    "transfer-none GObject param is passed without an extra ref" false
    (contains
       (method_code_with_widget_param ~transfer:Gir_gen_lib.Types.TransferNone)
       "g_object_ref")

(* score-library-rkw: Val_GBytes adopts (finalizer unrefs), so a
   transfer-none GBytes return must gain a reference first — GBytes maps
   to Ts_boxed g_bytes_get_type, whose g_boxed_copy is g_bytes_ref. *)
let gbytes_method_code ~transfer =
  let ctx = create_test_context () in
  let return_type =
    make_return_type ~name:"GLib.Bytes" ~c_type:(Some "GBytes*")
      ~transfer_ownership:transfer ()
  in
  let meth =
    make_gir_method ~method_name:"get_bytes"
      ~c_identifier:"gtk_css_section_get_bytes" ~return_type ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
    ~c_type:"GtkCssSection" meth "CssSection"

let test_gbytes_transfer_none_return_refs () =
  Alcotest.(check bool)
    "transfer-none GBytes return is g_boxed_copy'd (g_bytes_ref)" true
    (contains
       (gbytes_method_code ~transfer:Gir_gen_lib.Types.TransferNone)
       "g_boxed_copy(g_bytes_get_type(), result)")

let test_gbytes_transfer_full_return_plain () =
  Alcotest.(check bool)
    "transfer-full GBytes return is adopted without an extra ref" false
    (contains
       (gbytes_method_code ~transfer:Gir_gen_lib.Types.TransferFull)
       "g_boxed_copy")

(* ========================================================================= *)
(* Transfer-full char* returns and out-params must free the original.
   caml_copy_string only copies; the owned C string leaked on every call
   (gtk_text_buffer_get_text and siblings: 1 MB per keystroke on a 1 MB
   buffer). The array path already frees after copying — these pin the
   single-char* branch. *)
(* ========================================================================= *)

let string_return_code ~transfer ~nullable =
  let ctx = create_test_context () in
  let return_type =
    make_return_type ~name:"utf8" ~c_type:(Some "gchar*")
      ~transfer_ownership:transfer ~nullable ()
  in
  let meth =
    make_gir_method ~method_name:"get_text"
      ~c_identifier:"gtk_text_buffer_get_text" ~return_type ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
    ~c_type:"GtkTextBuffer" meth "TextBuffer"

let test_transfer_full_string_return_freed () =
  let code =
    string_return_code ~transfer:Gir_gen_lib.Types.TransferFull ~nullable:false
  in
  Alcotest.(check bool)
    "transfer-full char* return is copied then freed" true
    (contains code "copy_string_g_free(result)");
  Alcotest.(check bool)
    "the leaking plain copy is gone" false
    (contains code "caml_copy_string(result)")

let test_transfer_full_nullable_string_return_freed () =
  let code =
    string_return_code ~transfer:Gir_gen_lib.Types.TransferFull ~nullable:true
  in
  Alcotest.(check bool)
    "nullable transfer-full char* return uses the option twin" true
    (contains code "copy_string_g_free_option(result)")

let test_transfer_none_string_return_not_freed () =
  let code =
    string_return_code ~transfer:Gir_gen_lib.Types.TransferNone ~nullable:false
  in
  Alcotest.(check bool)
    "borrowed char* return is only copied" true
    (contains code "caml_copy_string(result)");
  Alcotest.(check bool)
    "and never freed" false
    (contains code "copy_string_g_free")

let test_transfer_full_string_out_param_freed () =
  let ctx = create_test_context () in
  let param_type =
    make_gir_type ~name:"utf8" ~c_type:"gchar**"
      ~transfer_ownership:Gir_gen_lib.Types.TransferFull ()
  in
  let meth =
    make_gir_method ~method_name:"get_strings"
      ~c_identifier:"gtk_widget_get_strings"
      ~return_type:(make_gir_type ~name:"none" ~c_type:"void" ())
      ~parameters:
        [
          make_gir_param ~param_name:"text" ~param_type
            ~direction:Gir_gen_lib.Types.Out ();
        ]
      ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in
  Alcotest.(check bool)
    "transfer-full char* out-param is copied then freed" true
    (contains code "copy_string_g_free(out1)")

(* ========================================================================= *)
(* Ref-counted non-GObject fundamentals (GtkExpression, GskRenderNode,
   GdkEvent, GParamSpec-rooted). Every g_object_ref / g_object_ref_sink /
   g_object_unref on one is an invalid G_OBJECT cast: the generator must
   use the hierarchy root's own ref/unref, resolved through the ancestry
   table in Refcounted_fundamentals. *)
(* ========================================================================= *)

let ctx_with_expression_classes () =
  let ctx = create_test_context () in
  let expression =
    Type_factory.make_gir_class ~class_name:"Expression"
      ~c_type:"GtkExpression" ()
  in
  let closure_expression =
    Type_factory.make_gir_class ~class_name:"ClosureExpression"
      ~c_type:"GtkClosureExpression" ~parent:"Expression" ()
  in
  {
    ctx with
    Gir_gen_lib.Types.classes =
      ctx.Gir_gen_lib.Types.classes @ [ expression; closure_expression ];
  }

let expression_param_code ~type_name ~c_type ~transfer =
  let ctx = ctx_with_expression_classes () in
  let param_type =
    make_gir_type ~name:type_name ~c_type ~transfer_ownership:transfer ()
  in
  let meth =
    make_gir_method ~method_name:"set_expression"
      ~c_identifier:"gtk_string_filter_set_expression"
      ~return_type:(make_gir_type ~name:"none" ~c_type:"void" ())
      ~parameters:[ make_gir_param ~param_name:"expression" ~param_type () ]
      ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
    ~c_type:"GtkStringFilter" meth "StringFilter"

let test_refcounted_transfer_full_param_uses_own_ref () =
  let code =
    expression_param_code ~type_name:"Expression" ~c_type:"GtkExpression*"
      ~transfer:Gir_gen_lib.Types.TransferFull
  in
  Alcotest.(check bool)
    "transfer-full GtkExpression param takes the type's own ref" true
    (contains code
       "gtk_expression_ref((GtkExpression*)GtkExpression_val(arg1))");
  Alcotest.(check bool)
    "and never g_object_ref (invalid cast)" false
    (contains code "g_object_ref")

let test_refcounted_subclass_param_resolves_through_ancestry () =
  let code =
    expression_param_code ~type_name:"ClosureExpression"
      ~c_type:"GtkClosureExpression*" ~transfer:Gir_gen_lib.Types.TransferFull
  in
  Alcotest.(check bool)
    "a subclass resolves to the root's ref through the parent chain" true
    (contains code "gtk_expression_ref((GtkExpression*)")

let expression_return_code ~transfer =
  let ctx = ctx_with_expression_classes () in
  let return_type =
    make_return_type ~name:"Expression" ~c_type:(Some "GtkExpression*")
      ~transfer_ownership:transfer ()
  in
  let meth =
    make_gir_method ~method_name:"get_expression"
      ~c_identifier:"gtk_drop_down_get_expression" ~return_type ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
    ~c_type:"GtkDropDown" meth "DropDown"

let test_refcounted_borrowed_return_uses_own_ref () =
  let code = expression_return_code ~transfer:Gir_gen_lib.Types.TransferNone in
  Alcotest.(check bool)
    "borrowed GtkExpression return takes the type's own ref" true
    (contains code "if (result) gtk_expression_ref((GtkExpression*)result);");
  Alcotest.(check bool)
    "and never g_object_ref_sink (invalid cast; sink also steals a float)"
    false
    (contains code "g_object_ref_sink")

let test_refcounted_owned_return_adopted_plainly () =
  let code = expression_return_code ~transfer:Gir_gen_lib.Types.TransferFull in
  Alcotest.(check bool)
    "an owned GtkExpression return is adopted without an extra ref" false
    (contains code "gtk_expression_ref")

let refcounted_ctor_code ~transfer =
  let ctx = ctx_with_expression_classes () in
  let ctor =
    make_gir_constructor ~ctor_name:"new"
      ~c_identifier:"gtk_closure_expression_new" ~ctor_return_transfer:transfer
      ()
  in
  Gir_gen_lib.Generate.C_stub_constructor.generate_c_constructor ~ctx
    ~c_type:"GtkClosureExpression" ~class_name:"ClosureExpression" ctor

let test_refcounted_ctor_never_sinks () =
  Alcotest.(check bool)
    "a transfer-full fundamental constructor takes no extra ref" false
    (contains
       (refcounted_ctor_code ~transfer:Gir_gen_lib.Types.TransferFull)
       "_ref");
  (* A transfer-none annotation on a fundamental's constructor is a GIR
     annotation bug (gsk_fill_node_new, gsk_stroke_node_new): the return
     is a new reference the caller owns. Taking one more on the
     annotation's word would leak every such node; sinking would be an
     invalid G_OBJECT cast. Adopt plainly. *)
  let transfer_none_code =
    refcounted_ctor_code ~transfer:Gir_gen_lib.Types.TransferNone
  in
  Alcotest.(check bool)
    "a transfer-none-annotated one is adopted plainly (no extra ref)" false
    (contains transfer_none_code "gtk_expression_ref");
  Alcotest.(check bool)
    "and never g_object_ref_sink" false
    (contains transfer_none_code "g_object_ref_sink")

let test_refcounted_forward_decls_use_own_unref () =
  let classes =
    [
      Type_factory.make_gir_class ~class_name:"RenderNode"
        ~c_type:"GskRenderNode" ();
      Type_factory.make_gir_class ~class_name:"ColorNode"
        ~c_type:"GskColorNode" ~parent:"RenderNode" ();
      Type_factory.make_gir_class ~class_name:"Renderer" ~c_type:"GskRenderer"
        ();
    ]
  in
  let decls =
    Gir_gen_lib.Generate.C_stub_class.generate_forward_decls
      ~namespace_prefix:"Gsk" ~classes ~interfaces:[]
  in
  Alcotest.(check bool)
    "a render-node subclass wraps through ml_refcounted_val_of_ext with the \
     root's unref"
    true
    (contains decls
       "#define Val_GskColorNode(obj) \
        ((value)(ml_refcounted_val_of_ext((obj), \
        (GDestroyNotify)gsk_render_node_unref)))");
  Alcotest.(check bool)
    "and extracts through ml_refcounted_ext_of_val" true
    (contains decls
       "#define GskColorNode_val(val) \
        ((GskColorNode*)ml_refcounted_ext_of_val(val))");
  Alcotest.(check bool)
    "a plain GObject class keeps the gobject wrapper" true
    (contains decls
       "#define Val_GskRenderer(obj) ((value)(ml_gobject_val_of_ext(obj)))")

let test_param_spec_expression_keyed_by_own_c_type () =
  let classes =
    [
      Type_factory.make_gir_class ~class_name:"ParamSpecExpression"
        ~c_type:"GtkParamSpecExpression" ~parent:"GObject.ParamSpec" ();
    ]
  in
  let decls =
    Gir_gen_lib.Generate.C_stub_class.generate_forward_decls
      ~namespace_prefix:"Gtk" ~classes ~interfaces:[]
  in
  Alcotest.(check bool)
    "GtkParamSpecExpression finalizes with g_param_spec_unref" true
    (contains decls "(GDestroyNotify)g_param_spec_unref")

let test_refcounted_cross_namespace_return () =
  (* Gtk referencing Gdk.Event: the ancestry walk happens in the Gdk
     entity map — a KeyEvent-typed borrowed return must take gdk_event_ref
     through its parent chain. *)
  let ctx = create_test_context () in
  let event_entity =
    make_cross_reference_entity ~cr_name:"Event"
      ~cr_type:(Crt_Class { parent = None; implements = [] })
      ~cr_c_type:"GdkEvent" ()
  in
  let key_event_entity =
    make_cross_reference_entity ~cr_name:"KeyEvent"
      ~cr_type:(Crt_Class { parent = Some "Event"; implements = [] })
      ~cr_c_type:"GdkKeyEvent" ()
  in
  let entities =
    Gir_gen_lib.Types.StringMap.add "KeyEvent" key_event_entity
      (Gir_gen_lib.Types.StringMap.add "Event" event_entity
         Gir_gen_lib.Types.StringMap.empty)
  in
  let ctx =
    {
      ctx with
      Gir_gen_lib.Types.cross_references =
        make_cross_reference_map [ Helpers.make_ncr "Gdk" entities ];
    }
  in
  let return_type =
    make_return_type ~name:"Gdk.KeyEvent" ~c_type:(Some "GdkKeyEvent*")
      ~transfer_ownership:Gir_gen_lib.Types.TransferNone ()
  in
  let meth =
    make_gir_method ~method_name:"get_current_event"
      ~c_identifier:"gtk_event_controller_get_current_event" ~return_type ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkEventController" meth "EventController"
  in
  Alcotest.(check bool)
    "a borrowed cross-namespace GdkKeyEvent return takes gdk_event_ref" true
    (contains code "if (result) gdk_event_ref((GdkEvent*)result);");
  Alcotest.(check bool)
    "and never g_object_ref_sink" false
    (contains code "g_object_ref_sink")

(* ========================================================================= *)
(* GList return element ownership (score-library-ole) *)
(* ========================================================================= *)

let list_conv_body ?(aliases_instance = false) ?(ctx = create_test_context ())
    ~xfer ~elem_name ~elem_c_type () =
  let elem_type = make_gir_type ~name:elem_name ~c_type:elem_c_type () in
  let _decl, body, _ret =
    Gir_gen_lib.C_stub_list_conv.generate_list_c_to_ml ~ctx ~var:"c_result"
      ~elem_type ~kind:`GList ~xfer ~aliases_instance ()
  in
  body

let test_list_borrowed_gobject_elements_ref_sink () =
  (* transfer-container: nodes are ours, ELEMENTS are borrowed — each must
     gain a ref before the owning wrapper's finalizer can unref it (the
     flow_box get_selected_children double-click crash class). *)
  let body =
    list_conv_body ~xfer:Gir_gen_lib.Types.TransferContainer
      ~elem_name:"Widget" ~elem_c_type:"GtkWidget*" ()
  in
  Alcotest.(check bool)
    "borrowed GObject list elements are ref_sunk" true
    (contains body "g_object_ref_sink");
  Alcotest.(check bool)
    "transfer-container frees the list nodes" true
    (contains body "g_list_free(c_result)")

let test_list_transfer_none_gobject_elements_ref_sink_no_free () =
  let body =
    list_conv_body ~xfer:Gir_gen_lib.Types.TransferNone ~elem_name:"Widget"
      ~elem_c_type:"GtkWidget*" ()
  in
  Alcotest.(check bool)
    "transfer-none list elements are ref_sunk" true
    (contains body "g_object_ref_sink");
  Alcotest.(check bool)
    "transfer-none never frees the callee-owned list" false
    (contains body "g_list_free")

let test_list_transfer_full_gobject_elements_plain () =
  let body =
    list_conv_body ~xfer:Gir_gen_lib.Types.TransferFull ~elem_name:"Widget"
      ~elem_c_type:"GtkWidget*" ()
  in
  Alcotest.(check bool)
    "owned GObject list elements are adopted without an extra ref" false
    (contains body "g_object_ref_sink");
  Alcotest.(check bool)
    "transfer-full frees the list nodes" true
    (contains body "g_list_free(c_result)")

let test_list_transfer_full_string_elements_free_full () =
  (* caml_copy_string copies each element, so the owned originals must be
     freed alongside the nodes. *)
  let body =
    list_conv_body ~xfer:Gir_gen_lib.Types.TransferFull ~elem_name:"utf8"
      ~elem_c_type:"gchar*" ()
  in
  Alcotest.(check bool)
    "transfer-full string list frees elements too" true
    (contains body "g_list_free_full(c_result, g_free)")

(* ------------------------------------------------------------------ *)
(* Bare GObject.Object / GObject.InitiallyUnowned.
   These two are mapped by hand (there is no GObject-2.0.gir), so they are the
   one pair of GObject types that could carry the wrong transfer_strategy --
   and did. Ts_none read as "ownership-agnostic value" everywhere, so a
   borrowed bare GObject reached ml_gobject_val_of_ext (which does not ref, by
   contract) while finalize_gobject unconditionally unrefs it. *)

let bare_gobject_return_code ~name ~transfer =
  let ctx = create_test_context () in
  let return_type =
    make_return_type ~name ~c_type:(Some "GObject*")
      ~transfer_ownership:transfer ()
  in
  let meth =
    make_gir_method ~method_name:"get_object"
      ~c_identifier:"gtk_builder_get_object" ~return_type ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx ~c_type:"GtkBuilder"
    meth "Builder"

let test_bare_gobject_transfer_none_return_refs () =
  List.iter
    (fun name ->
      let code =
        bare_gobject_return_code ~name ~transfer:Gir_gen_lib.Types.TransferNone
      in
      Alcotest.(check bool)
        (Printf.sprintf "borrowed %s return takes a plain reference" name)
        true
        (contains code "g_object_ref(result)");
      (* ref_sink on a borrowed pointer would CLAIM a float its real owner
         still holds (task-14 re-review N2). *)
      Alcotest.(check bool)
        (Printf.sprintf "borrowed %s return never ref_sinks" name)
        false
        (contains code "g_object_ref_sink"))
    [ "GObject.Object"; "GObject.InitiallyUnowned" ]

let test_bare_gobject_transfer_full_return_plain () =
  Alcotest.(check bool)
    "an owned bare GObject return is adopted without an extra ref" false
    (contains
       (bare_gobject_return_code ~name:"GObject.Object"
          ~transfer:Gir_gen_lib.Types.TransferFull)
       "g_object_ref")

(* gtk_builder_get_objects: the list twin of the above. Its elements are bare
   GObject.Objects and are borrowed (transfer-ownership="container", "this
   function does not increment the reference counts of the returned
   objects"), so each needs a reference before the wrapper adopts it. *)
let test_bare_gobject_list_elements_ref_sink () =
  List.iter
    (fun name ->
      let body =
        list_conv_body ~xfer:Gir_gen_lib.Types.TransferContainer ~elem_name:name
          ~elem_c_type:"GObject*" ()
      in
      Alcotest.(check bool)
        (Printf.sprintf "borrowed %s list elements are ref_sunk" name)
        true
        (contains body "g_object_ref_sink(_tmp->data)");
      Alcotest.(check bool)
        "and the converter is still the hand-written one" true
        (contains body "ml_gobject_val_of_ext"))
    [ "GObject.Object"; "GObject.InitiallyUnowned" ]

(* ------------------------------------------------------------------ *)
(* (return-aliases-instance): a transfer-full list whose elements ARE the
   instance parameter the callee took ownership of. Only
   pango_glyph_item_apply_attrs in the bundled GIRs. *)

(* A value-like boxed record: g_boxed_copy'ing converter, so the transfer-full
   path frees the owned originals beside the nodes. *)
let ctx_with_glyph_item () =
  let ctx = create_test_context () in
  let glyph_item : Gir_gen_lib.Types.gir_record =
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

let test_list_transfer_full_boxed_elements_freed_by_default () =
  let body =
    list_conv_body ~ctx:(ctx_with_glyph_item ())
      ~xfer:Gir_gen_lib.Types.TransferFull ~elem_name:"GlyphItem"
      ~elem_c_type:"PangoGlyphItem*" ()
  in
  Alcotest.(check bool)
    "value-like boxed elements are freed alongside the nodes" true
    (contains body "g_boxed_free(pango_glyph_item_get_type()")

let test_list_aliasing_instance_frees_nodes_only () =
  (* The free loop above would free the pointer the instance's own wrapper
     still owns: a double free of the caller's record on the next
     collection, and a dangling `self` the moment the call returns. *)
  let body =
    list_conv_body ~aliases_instance:true ~ctx:(ctx_with_glyph_item ())
      ~xfer:Gir_gen_lib.Types.TransferFull ~elem_name:"GlyphItem"
      ~elem_c_type:"PangoGlyphItem*" ()
  in
  Alcotest.(check bool)
    "no per-element free when the elements alias the instance" false
    (contains body "g_boxed_free");
  Alcotest.(check bool)
    "the list nodes are still freed" true
    (contains body "g_list_free(c_result)");
  Alcotest.(check bool)
    "and the generated C says why" true
    (contains body "return-aliases-instance")

(* The flag must not leak into transfer modes that do not free elements. *)
let test_aliasing_instance_is_inert_on_transfer_container () =
  let body =
    list_conv_body ~aliases_instance:true ~ctx:(ctx_with_glyph_item ())
      ~xfer:Gir_gen_lib.Types.TransferContainer ~elem_name:"GlyphItem"
      ~elem_c_type:"PangoGlyphItem*" ()
  in
  let plain =
    list_conv_body ~ctx:(ctx_with_glyph_item ())
      ~xfer:Gir_gen_lib.Types.TransferContainer ~elem_name:"GlyphItem"
      ~elem_c_type:"PangoGlyphItem*" ()
  in
  Alcotest.(check string) "transfer-container output is unchanged" plain body

(* ========================================================================= *)
(* Test Suite *)
(* ========================================================================= *)

let tests =
  [
    (* Constructor tests *)
    Alcotest.test_case "Simple constructor (0 params)" `Quick
      test_simple_constructor;
    Alcotest.test_case "Constructor with parameters" `Quick
      test_constructor_with_params;
    Alcotest.test_case "Constructor with 6+ params (bytecode/native split)"
      `Quick test_constructor_many_params;
    (* Method tests *)
    Alcotest.test_case "Simple method (void return)" `Quick test_simple_method;
    Alcotest.test_case "Method with return value" `Quick
      test_method_with_return_value;
    Alcotest.test_case "Method with 6+ params (bytecode/native split)" `Quick
      test_method_many_params;
    Alcotest.test_case "Method with 11 params (CAMLxparam chunking)" `Quick
      test_method_camlxparam_chunking;
    (* Type validation tests *)
    Alcotest.test_case "Constructor uses correct type conversion" `Quick
      test_constructor_type_conversion;
    Alcotest.test_case "Method calls underlying C function" `Quick
      test_method_calls_c_function;
    Alcotest.test_case "Variable declarations are parsed" `Quick
      test_variable_declarations;
    Alcotest.test_case "Parameter flow to return value" `Quick
      test_parameter_flow_to_return;
    Alcotest.test_case "Bytecode calls native function" `Quick
      test_bytecode_calls_native;
    (* Record type tests *)
    Alcotest.test_case "Non-opaque record return type" `Quick
      test_non_opaque_record_return;
    Alcotest.test_case "Non-opaque record parameter" `Quick
      test_non_opaque_record_parameter;
    Alcotest.test_case "Opaque record return type" `Quick
      test_opaque_record_return;
    Alcotest.test_case "Opaque record parameter" `Quick
      test_opaque_record_parameter;
    Alcotest.test_case "Nullable record return type" `Quick
      test_nullable_record_return;
    Alcotest.test_case "Nullable record parameter" `Quick
      test_nullable_record_parameter;
    Alcotest.test_case "Boxed record transfer-none emits g_boxed_copy" `Quick
      test_boxed_record_transfer_none_emits_g_boxed_copy;
    Alcotest.test_case "Boxed record transfer-full does not emit g_boxed_copy"
      `Quick test_boxed_record_transfer_full_no_g_boxed_copy;
    (* Constructor ref_sink gating (score-library-eqr) *)
    Alcotest.test_case "Ctor transfer-none emits ref_sink" `Quick
      test_ctor_transfer_none_ref_sinks;
    Alcotest.test_case "Ctor transfer-floating emits ref_sink" `Quick
      test_ctor_transfer_floating_ref_sinks;
    Alcotest.test_case "Ctor transfer-full omits ref_sink" `Quick
      test_ctor_transfer_full_no_ref_sink;
    Alcotest.test_case "Ctor of a non-GInitiallyUnowned class never sinks"
      `Quick test_ctor_non_initially_unowned_never_sinks;
    Alcotest.test_case "Transfer-full GObject param gets its own ref" `Quick
      test_transfer_full_gobject_param_gets_own_ref;
    Alcotest.test_case "Transfer-none GObject param passed plainly" `Quick
      test_transfer_none_gobject_param_passed_plainly;
    Alcotest.test_case "GBytes transfer-none return gains a ref" `Quick
      test_gbytes_transfer_none_return_refs;
    Alcotest.test_case "GBytes transfer-full return adopted plainly" `Quick
      test_gbytes_transfer_full_return_plain;
    (* Transfer-full char* returns/out-params free the original *)
    Alcotest.test_case "transfer-full char* return is freed" `Quick
      test_transfer_full_string_return_freed;
    Alcotest.test_case "nullable transfer-full char* return is freed" `Quick
      test_transfer_full_nullable_string_return_freed;
    Alcotest.test_case "transfer-none char* return is not freed" `Quick
      test_transfer_none_string_return_not_freed;
    Alcotest.test_case "transfer-full char* out-param is freed" `Quick
      test_transfer_full_string_out_param_freed;
    (* Ref-counted non-GObject fundamentals *)
    Alcotest.test_case "refcounted transfer-full param uses own ref" `Quick
      test_refcounted_transfer_full_param_uses_own_ref;
    Alcotest.test_case "refcounted subclass resolves through ancestry" `Quick
      test_refcounted_subclass_param_resolves_through_ancestry;
    Alcotest.test_case "refcounted borrowed return uses own ref" `Quick
      test_refcounted_borrowed_return_uses_own_ref;
    Alcotest.test_case "refcounted owned return adopted plainly" `Quick
      test_refcounted_owned_return_adopted_plainly;
    Alcotest.test_case "refcounted constructor never sinks" `Quick
      test_refcounted_ctor_never_sinks;
    Alcotest.test_case "refcounted forward decls use own unref" `Quick
      test_refcounted_forward_decls_use_own_unref;
    Alcotest.test_case "ParamSpecExpression keyed by own c_type" `Quick
      test_param_spec_expression_keyed_by_own_c_type;
    Alcotest.test_case "refcounted cross-namespace return uses own ref" `Quick
      test_refcounted_cross_namespace_return;
    (* GList element ownership (score-library-ole) *)
    Alcotest.test_case "List transfer-container ref_sinks elements" `Quick
      test_list_borrowed_gobject_elements_ref_sink;
    Alcotest.test_case "List transfer-none ref_sinks elements, no free" `Quick
      test_list_transfer_none_gobject_elements_ref_sink_no_free;
    Alcotest.test_case "List transfer-full adopts elements plainly" `Quick
      test_list_transfer_full_gobject_elements_plain;
    Alcotest.test_case "List transfer-full strings use free_full" `Quick
      test_list_transfer_full_string_elements_free_full;
    Alcotest.test_case "bare GObject transfer-none return takes a ref" `Quick
      test_bare_gobject_transfer_none_return_refs;
    Alcotest.test_case "bare GObject transfer-full return adopted plainly"
      `Quick test_bare_gobject_transfer_full_return_plain;
    Alcotest.test_case "bare GObject list elements are ref_sunk" `Quick
      test_bare_gobject_list_elements_ref_sink;
    Alcotest.test_case "List transfer-full boxed elements are freed" `Quick
      test_list_transfer_full_boxed_elements_freed_by_default;
    Alcotest.test_case
      "List aliasing its instance frees nodes only (return-aliases-instance)"
      `Quick test_list_aliasing_instance_frees_nodes_only;
    Alcotest.test_case "return-aliases-instance is inert on transfer-container"
      `Quick test_aliasing_instance_is_inert_on_transfer_container;
    (* Header file naming tests (Stage 1: Phase 2) *)
    Alcotest.test_case "Header file uses <ns>_decls.h naming" `Quick
      test_header_file_naming;
    Alcotest.test_case "Header guard uses _<ns>_decls_h_ format" `Quick
      test_header_guard_format;
  ]
