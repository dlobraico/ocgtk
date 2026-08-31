(* Out and InOut Parameter Tests *)

open Type_factory

(* ========================================================================= *)
(* Out Parameter Tests *)
(* ========================================================================= *)

let test_simple_out_param_declaration () =
  let meth =
    make_gir_method ~method_name:"get_size" ~c_identifier:"gtk_widget_get_size"
      ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"width" ~param_type:gint_type
            ~direction:Out ();
          make_gir_param ~param_name:"height" ~param_type:gint_type
            ~direction:Out ();
        ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"simple out param declaration"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  Alcotest.(check bool)
    "Declares width out param" true
    (C_validation.has_out_param_decl func "width" "gint");
  Alcotest.(check bool)
    "Declares height out param" true
    (C_validation.has_out_param_decl func "height" "gint")

let test_out_param_passed_by_reference () =
  let meth =
    make_gir_method ~method_name:"get_position"
      ~c_identifier:"gtk_widget_get_position" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"x" ~param_type:gint_type ~direction:Out ();
          make_gir_param ~param_name:"y" ~param_type:gint_type ~direction:Out ();
        ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method
      ~log_label:"out param passed by reference" ~c_type:"GtkWidget"
      ~class_name:"Widget" meth
  in
  Alcotest.(check bool)
    "x passed by reference" true
    (C_validation.out_param_passed_by_ref func "x" "gtk_widget_get_position");
  Alcotest.(check bool)
    "y passed by reference" true
    (C_validation.out_param_passed_by_ref func "y" "gtk_widget_get_position")

let test_out_param_with_return_value () =
  let meth =
    make_gir_method ~method_name:"query_size"
      ~c_identifier:"gtk_widget_query_size" ~return_type:gboolean_type
      ~parameters:
        [
          make_gir_param ~param_name:"width" ~param_type:gint_type
            ~direction:Out ();
        ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"out param with return value"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  Alcotest.(check bool)
    "Has out param declaration" true
    (C_validation.has_out_param_decl func "width" "gint");
  Alcotest.(check bool)
    "Has return statement" true
    (C_ast.has_return_stmt func.C_ast.body)

let test_inout_parameter () =
  let meth =
    make_gir_method ~method_name:"transform"
      ~c_identifier:"gtk_widget_transform" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"value" ~param_type:gint_type
            ~direction:InOut ();
        ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"inout parameter"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  Alcotest.(check bool)
    "Declares InOut parameter" true
    (C_validation.has_out_param_decl func "value" "gint")

let test_multiple_out_params () =
  let meth =
    make_gir_method ~method_name:"get_bounds"
      ~c_identifier:"gtk_widget_get_bounds" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"x" ~param_type:gint_type ~direction:Out ();
          make_gir_param ~param_name:"y" ~param_type:gint_type ~direction:Out ();
          make_gir_param ~param_name:"width" ~param_type:gint_type
            ~direction:Out ();
          make_gir_param ~param_name:"height" ~param_type:gint_type
            ~direction:Out ();
        ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"multiple out params"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  let var_decls = C_ast.get_var_decls func in
  Alcotest.(check bool)
    "Has at least 4 variable declarations" true
    (List.length var_decls >= 4)

let test_out_param_no_ocaml_input () =
  let meth =
    make_gir_method ~method_name:"get_width"
      ~c_identifier:"gtk_widget_get_width" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"width" ~param_type:gint_type
            ~direction:Out ();
        ]
      ()
  in
  let func =
    Helpers.generate_and_find_c_method ~log_label:"out param no ocaml input"
      ~c_type:"GtkWidget" ~class_name:"Widget" meth
  in
  Alcotest.(check int) "Has only self parameter" 1 (C_ast.get_param_count func)

(* ========================================================================= *)
(* Record out-parameter copy-out.

   A by-value record out-parameter is a C stack local; wrapping its ADDRESS
   through an adopting Val_<CType> converter is a read-after-return plus a
   finalizer that frees stack memory (gtk_widget_compute_bounds's
   graphene_rect_t was the live reproduction). The stub must allocate and
   copy on the way out — g_boxed_copy for boxed records, g_memdup2 for
   GType-less ones — while records whose converter already COPIES
   (value-like: Val_X = copy_X) must stay untouched, or the copy would
   leak. *)
(* ========================================================================= *)

let contains code needle =
  let re = Str.regexp_string needle in
  try
    ignore (Str.search_forward re code 0);
    true
  with Not_found -> false

let record_out_method_code ~record ~param_c_type
    ?(direction = Gir_gen_lib.Types.Out) () =
  let ctx = Helpers.create_test_context () in
  let ctx = { ctx with Gir_gen_lib.Types.records = [ record ] } in
  let param_type =
    make_gir_type ~name:record.Gir_gen_lib.Types.record_name
      ~c_type:param_c_type ()
  in
  let meth =
    make_gir_method ~method_name:"get_bounds"
      ~c_identifier:"gtk_widget_get_bounds" ~return_type:void_type
      ~parameters:
        [ make_gir_param ~param_name:"bounds" ~param_type ~direction () ]
      ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx ~c_type:"GtkWidget"
    meth "Widget"

let boxed_rect_record =
  make_gir_record ~record_name:"Rect" ~c_type:"TestRect"
    ~glib_type_name:"TestRect" ~glib_get_type:"test_rect_get_type" ()

let plain_rect_record = make_gir_record ~record_name:"Rect" ~c_type:"TestRect" ()

let value_like_rect_record =
  make_gir_record ~record_name:"Rect" ~c_type:"TestRect"
    ~glib_type_name:"TestRect" ~glib_get_type:"test_rect_get_type"
    ~methods:
      [
        make_gir_method ~method_name:"copy" ~c_identifier:"test_rect_copy"
          ~return_type:(make_gir_type ~name:"Rect" ~c_type:"TestRect*" ())
          ();
      ]
    ()

let test_boxed_record_out_param_copies () =
  let code =
    record_out_method_code ~record:boxed_rect_record ~param_c_type:"TestRect*"
      ()
  in
  Alcotest.(check bool)
    "boxed record out-param is g_boxed_copy'd out of the stack local" true
    (contains code "Val_TestRect(g_boxed_copy(test_rect_get_type(), &out1))");
  Alcotest.(check bool)
    "the raw stack address is no longer wrapped" false
    (contains code "Val_TestRect(&out1)")

let test_gtype_less_record_out_param_memdups () =
  let code =
    record_out_method_code ~record:plain_rect_record ~param_c_type:"TestRect*"
      ()
  in
  Alcotest.(check bool)
    "GType-less record out-param is g_memdup2'd (its finalizer is g_free)"
    true
    (contains code
       "Val_TestRect((TestRect*)g_memdup2(&out1, sizeof(TestRect)))")

let test_value_like_record_out_param_unchanged () =
  let code =
    record_out_method_code ~record:value_like_rect_record
      ~param_c_type:"TestRect*" ()
  in
  Alcotest.(check bool)
    "a copying converter still receives the stack address directly" true
    (contains code "Val_TestRect(&out1)");
  Alcotest.(check bool)
    "and no second copy is inserted (that would leak)" false
    (contains code "g_boxed_copy")

let test_inout_record_param_copies_pointer_not_address () =
  (* The InOut stub declares [TestRect *inout1 = &inout1_val], so the
     conversion must copy through the POINTER — [&inout1] would wrap a
     TestRect** as a TestRect. *)
  let code =
    record_out_method_code ~record:boxed_rect_record ~param_c_type:"TestRect*"
      ~direction:InOut ()
  in
  Alcotest.(check bool)
    "inout record is copied through the pointer variable" true
    (contains code "Val_TestRect(g_boxed_copy(test_rect_get_type(), inout1))");
  Alcotest.(check bool)
    "the address of the pointer variable is never taken" false
    (contains code "&inout1)")

let cross_ns_record_out_code ~value_like =
  let ctx = Helpers.create_test_context () in
  let rect_entity =
    make_cross_reference_entity ~cr_name:"Rect"
      ~cr_type:
        (Crt_Record
           {
             opaque = false;
             get_type_func = Some "graphene_rect_get_type";
             value_like;
           })
      ~cr_c_type:"graphene_rect_t" ()
  in
  let entities =
    Gir_gen_lib.Types.StringMap.add "Rect" rect_entity
      Gir_gen_lib.Types.StringMap.empty
  in
  let ctx =
    {
      ctx with
      Gir_gen_lib.Types.cross_references =
        make_cross_reference_map [ Helpers.make_ncr "Graphene" entities ];
    }
  in
  let param_type =
    make_gir_type ~name:"Graphene.Rect" ~c_type:"graphene_rect_t*" ()
  in
  let meth =
    make_gir_method ~method_name:"compute_bounds"
      ~c_identifier:"gtk_widget_compute_bounds" ~return_type:gboolean_type
      ~parameters:
        [ make_gir_param ~param_name:"bounds" ~param_type ~direction:Out () ]
      ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx ~c_type:"GtkWidget"
    meth "Widget"

let test_cross_namespace_record_out_param_copies () =
  let code = cross_ns_record_out_code ~value_like:false in
  Alcotest.(check bool)
    "cross-namespace adopting record out-param is g_boxed_copy'd (the \
     compute_bounds shape)"
    true
    (contains code
       "Val_graphene_rect_t(g_boxed_copy(graphene_rect_get_type(), &out1))")

let test_cross_namespace_value_like_record_out_param_unchanged () =
  let code = cross_ns_record_out_code ~value_like:true in
  Alcotest.(check bool)
    "a cross-namespace copying converter still gets the stack address" true
    (contains code "Val_graphene_rect_t(&out1)");
  Alcotest.(check bool)
    "no double copy" false
    (contains code "g_boxed_copy")

let test_gvalue_out_param_unchanged () =
  (* GObject.Value maps to Val_GValue_copy, which copies; the out-param must
     keep passing the stack GValue's address with no inserted copy. *)
  let param_type =
    make_gir_type ~name:"GObject.Value" ~c_type:"GValue*" ()
  in
  let meth =
    make_gir_method ~method_name:"get_value"
      ~c_identifier:"gtk_widget_get_value" ~return_type:gboolean_type
      ~parameters:
        [ make_gir_param ~param_name:"value" ~param_type ~direction:Out () ]
      ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method
      ~ctx:(Helpers.create_test_context ()) ~c_type:"GtkWidget" meth "Widget"
  in
  Alcotest.(check bool)
    "GValue out-param still goes through Val_GValue_copy(&out1)" true
    (contains code "Val_GValue_copy(&out1)")

(* ========================================================================= *)
(* Array out-parameters of by-value records — the class the scalar fix did
   not cover (fix round 1, review C1). A fixed-size stack array
   (graphene_rect_get_vertices: `graphene_vec2_t out1[4];`) wrapped
   [&out1[i]] through an adopting converter — read-after-return per
   element; a heap array (gdk_display_map_keyval) wrapped INTERIOR
   pointers of a transfer-full block the stub then g_free'd whole —
   use-after-free plus finalizers freeing memory they do not own. The
   element conversion now copies through the same rule as the scalar
   path. *)
(* ========================================================================= *)

let fixed_array_out_code ~record ~elem_c_type ~fixed_size =
  let ctx = Helpers.create_test_context () in
  let ctx = { ctx with Gir_gen_lib.Types.records = [ record ] } in
  let element_type =
    make_gir_type ~name:record.Gir_gen_lib.Types.record_name
      ~c_type:elem_c_type ()
  in
  let param_type =
    make_gir_type ~name:record.Gir_gen_lib.Types.record_name
      ~c_type:(elem_c_type ^ "*")
      ~array:(make_gir_array ~fixed_size ~element_type ())
      ()
  in
  let meth =
    make_gir_method ~method_name:"get_vertices"
      ~c_identifier:"gtk_widget_get_vertices" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"vertices" ~param_type
            ~direction:Gir_gen_lib.Types.Out ~caller_allocates:true ();
        ]
      ()
  in
  Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx ~c_type:"GtkWidget"
    meth "Widget"

let test_fixed_array_out_param_elements_copied () =
  let code =
    fixed_array_out_code ~record:boxed_rect_record ~elem_c_type:"TestRect"
      ~fixed_size:4
  in
  Alcotest.(check bool)
    "stack-array elements are g_boxed_copy'd before the adopting wrap" true
    (contains code
       "Val_TestRect(g_boxed_copy(test_rect_get_type(), &out1[i]))");
  Alcotest.(check bool)
    "no element wraps the raw stack slot" false
    (contains code "Val_TestRect(&out1[i])")

let test_fixed_array_out_param_value_like_unchanged () =
  let code =
    fixed_array_out_code ~record:value_like_rect_record ~elem_c_type:"TestRect"
      ~fixed_size:4
  in
  Alcotest.(check bool)
    "a copying converter still receives the element address directly" true
    (contains code "Val_TestRect(&out1[i])");
  Alcotest.(check bool)
    "and no second copy is inserted" false
    (contains code "g_boxed_copy")

let test_heap_array_out_param_elements_copied_then_freed () =
  (* gdk_display_map_keyval's shape: transfer-full heap array of a
     GType-less record, with an out length. Elements must be copied out
     (g_memdup2 — the converter's finalizer is g_free) BEFORE the
     container free; the container free must survive. *)
  let ctx = Helpers.create_test_context () in
  let ctx = { ctx with Gir_gen_lib.Types.records = [ plain_rect_record ] } in
  let element_type = make_gir_type ~name:"Rect" ~c_type:"TestRect" () in
  let param_type =
    make_gir_type ~name:"Rect" ~c_type:"TestRect**"
      ~transfer_ownership:Gir_gen_lib.Types.TransferFull
      ~array:(make_gir_array ~length:1 ~element_type ())
      ()
  in
  let n_param_type = make_gir_type ~name:"gint" ~c_type:"gint*" () in
  let meth =
    make_gir_method ~method_name:"map_keyval"
      ~c_identifier:"gdk_display_map_keyval" ~return_type:gboolean_type
      ~parameters:
        [
          make_gir_param ~param_name:"keys" ~param_type
            ~direction:Gir_gen_lib.Types.Out ();
          make_gir_param ~param_name:"n_keys" ~param_type:n_param_type
            ~direction:Gir_gen_lib.Types.Out ();
        ]
      ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GdkDisplay" meth "Display"
  in
  Alcotest.(check bool)
    "heap-array elements are g_memdup2'd out of the transfer-full block" true
    (contains code "g_memdup2(&out1[i], sizeof(TestRect))");
  Alcotest.(check bool)
    "no element adopts an interior pointer" false
    (contains code "Val_TestRect(&out1[i])");
  Alcotest.(check bool)
    "the transfer-full container is still freed" true
    (contains code "g_free(out1);")

let test_nullable_record_out_param_never_reaches_val_option () =
  (* Val_option double-evaluates its pointer argument (wrappers.h), so a
     copying expression must never be its argument — the copy would run
     twice and leak one. A nullable-annotated by-value record out-param
     (no NULL exists to represent, the local is a struct) must keep the
     plain copy conversion. If a genuinely nullable adopting conversion
     ever appears, it needs a function twin like
     copy_string_g_free_option, and this test is the tripwire. *)
  let ctx = Helpers.create_test_context () in
  let ctx = { ctx with Gir_gen_lib.Types.records = [ boxed_rect_record ] } in
  let param_type =
    make_gir_type ~name:"Rect" ~c_type:"TestRect*" ~nullable:true ()
  in
  let meth =
    make_gir_method ~method_name:"get_bounds"
      ~c_identifier:"gtk_widget_get_bounds" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"bounds" ~param_type ~nullable:true
            ~direction:Gir_gen_lib.Types.Out ();
        ]
      ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in
  Alcotest.(check bool)
    "the copy stays a plain conversion" true
    (contains code "Val_TestRect(g_boxed_copy(test_rect_get_type(), &out1))");
  Alcotest.(check bool)
    "and never sits inside Val_option (double evaluation)" false
    (contains code "Val_option")

let test_array_return_record_elements_copied () =
  (* The same element conversion serves array RETURNS: a transfer-full
     array of boxed records frees its container after per-element
     copies. *)
  let ctx = Helpers.create_test_context () in
  let ctx = { ctx with Gir_gen_lib.Types.records = [ boxed_rect_record ] } in
  let element_type = make_gir_type ~name:"Rect" ~c_type:"TestRect" () in
  let return_type =
    make_return_type ~name:"Rect" ~c_type:(Some "TestRect*")
      ~transfer_ownership:Gir_gen_lib.Types.TransferFull
      ~array:(make_gir_array ~fixed_size:4 ~element_type ())
      ()
  in
  let meth =
    make_gir_method ~method_name:"get_rects"
      ~c_identifier:"gtk_widget_get_rects" ~return_type ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method ~ctx
      ~c_type:"GtkWidget" meth "Widget"
  in
  Alcotest.(check bool)
    "returned array elements are g_boxed_copy'd" true
    (contains code "g_boxed_copy(test_rect_get_type(), &result[i])")

let test_gsize_array_out_param_converts_by_value () =
  (* Surfaced by the corrected array sweep: Val_gsize is a value macro
     (Val_long over a cast) missing from the primitive-converter list, so
     a gsize[4] out-param element was converted as Val_gsize(&out1[i]) —
     the slot's ADDRESS cast to gsize
     (gdk_texture_downloader_download_bytes_with_planes's offsets and
     strides read as garbage). *)
  let param_type =
    make_gir_type ~name:"gsize" ~c_type:"gsize*"
      ~array:
        (make_gir_array ~fixed_size:4
           ~element_type:(make_gir_type ~name:"gsize" ~c_type:"gsize" ())
           ())
      ()
  in
  let meth =
    make_gir_method ~method_name:"download"
      ~c_identifier:"gdk_texture_downloader_download" ~return_type:void_type
      ~parameters:
        [
          make_gir_param ~param_name:"offsets" ~param_type
            ~direction:Gir_gen_lib.Types.Out ~caller_allocates:true ();
        ]
      ()
  in
  let code =
    Gir_gen_lib.Generate.C_stub_method.generate_c_method
      ~ctx:(Helpers.create_test_context ()) ~c_type:"GdkTextureDownloader"
      meth "TextureDownloader"
  in
  Alcotest.(check bool)
    "gsize elements are converted by value" true
    (contains code "Val_gsize(out1[i])");
  Alcotest.(check bool)
    "never by address" false
    (contains code "Val_gsize(&out1[i])")

(* ========================================================================= *)
(* Test Suite *)
(* ========================================================================= *)

let tests =
  [
    Alcotest.test_case "Simple out parameter declaration" `Quick
      test_simple_out_param_declaration;
    Alcotest.test_case "Out parameter passed by reference" `Quick
      test_out_param_passed_by_reference;
    Alcotest.test_case "Out parameter with return value" `Quick
      test_out_param_with_return_value;
    Alcotest.test_case "InOut parameter" `Quick test_inout_parameter;
    Alcotest.test_case "Multiple out parameters" `Quick test_multiple_out_params;
    Alcotest.test_case "Out param not in OCaml input" `Quick
      test_out_param_no_ocaml_input;
    Alcotest.test_case "Boxed record out-param is copied out" `Quick
      test_boxed_record_out_param_copies;
    Alcotest.test_case "GType-less record out-param is memdup'd out" `Quick
      test_gtype_less_record_out_param_memdups;
    Alcotest.test_case "Value-like record out-param is not double-copied"
      `Quick test_value_like_record_out_param_unchanged;
    Alcotest.test_case "InOut record copies through the pointer" `Quick
      test_inout_record_param_copies_pointer_not_address;
    Alcotest.test_case "Cross-namespace record out-param is copied out" `Quick
      test_cross_namespace_record_out_param_copies;
    Alcotest.test_case
      "Cross-namespace value-like record out-param is not double-copied"
      `Quick test_cross_namespace_value_like_record_out_param_unchanged;
    Alcotest.test_case "GValue out-param conversion is unchanged" `Quick
      test_gvalue_out_param_unchanged;
    Alcotest.test_case "Fixed-size array out-param elements are copied" `Quick
      test_fixed_array_out_param_elements_copied;
    Alcotest.test_case "Value-like array elements are not double-copied"
      `Quick test_fixed_array_out_param_value_like_unchanged;
    Alcotest.test_case "Heap array out-param elements copied, container freed"
      `Quick test_heap_array_out_param_elements_copied_then_freed;
    Alcotest.test_case "Array-return record elements are copied" `Quick
      test_array_return_record_elements_copied;
    Alcotest.test_case "Nullable record out-param never reaches Val_option"
      `Quick test_nullable_record_out_param_never_reaches_val_option;
    Alcotest.test_case "gsize array elements convert by value" `Quick
      test_gsize_array_out_param_converts_by_value;
  ]
