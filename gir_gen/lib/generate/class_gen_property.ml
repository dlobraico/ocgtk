(* Property generation for class generation *)

[@@@warning "-32-33"]

open StdLabels
open Printf
open Types

(* Use Class_gen_helpers for shared functions
   Note: open StdLabels is needed here despite Class_gen_helpers having it,
   because opens don't propagate through include *)
include Class_gen_helpers

let map_param_sig ~ctx ~same_cluster_classes:_ ~current_layer2_module p =
  (* Regular type *)
  let gir_type =
    { p.param_type with nullable = p.nullable || p.param_type.nullable }
  in
  Class_gen_type_resolution.resolve_ocaml_type ~ctx ~current_layer2_module
    ~gir_type
  |> Option.get

(* Generic property code generation - refactoring #6 *)
let generate_property_code ~ctx ~class_name ~methods ~seen ~generate_getter
    ~generate_setter (prop : gir_property) =
  if not (Filtering.should_generate_property ~ctx ~class_name ~methods prop)
  then ("", seen)
  else
    let prop_snake = Utils.ocaml_property_name prop.prop_name in
    if StringSet.mem prop_snake seen && StringSet.mem ("set_" ^ prop_snake) seen
    then ("", seen)
    else
      let buf = Buffer.create 128 in

      (* Generate getter if readable and not already seen *)
      if prop.readable && not (StringSet.mem prop_snake seen) then begin
        let code = generate_getter prop prop_snake in
        Buffer.add_string buf code
      end;
      let seen = StringSet.add prop_snake seen in

      (* Generate setter if writable and not already seen *)
      if
        prop.writable && (not prop.construct_only)
        && not (StringSet.mem ("set_" ^ prop_snake) seen)
      then begin
        let code = generate_setter prop prop_snake in
        Buffer.add_string buf code
      end;

      let seen =
        if prop.writable && not prop.construct_only then
          StringSet.add ("set_" ^ prop_snake) seen
        else seen
      in
      (Buffer.contents buf, seen)

let generate_property_methods ~ctx ~module_name ~current_layer2_module ~seen
    ~same_cluster_classes:_ (prop : gir_property) =
  let generate_getter _prop prop_snake =
    let method_name = prop_snake |> Utils.sanitize_identifier in
    let impl =
      match
        Class_gen_type_resolution.resolve_layer2_class_name ~ctx
          ~current_layer2_module ~gir_type:prop.prop_type
      with
      | Some class_name ->
          if prop.prop_type.nullable then
            sprintf "(%s.get_%s obj) |> Option.map (fun x -> new %s x)"
              module_name prop_snake class_name
          else
            sprintf "new %s (%s.get_%s obj)" class_name module_name prop_snake
      | _ -> sprintf "%s.get_%s obj" module_name prop_snake
    in
    sprintf "  method %s = %s\n" method_name impl
  in
  let generate_setter _prop prop_snake =
    let method_name = "set_" ^ prop_snake |> Utils.sanitize_identifier in

    (* A nullable property is [X option] at layer 1 too -- the generated
       external takes the option -- so the option is threaded through rather
       than taken apart. Unwrapping it here used to produce
       [match v with Some v -> set obj v | None -> set obj None], which hands
       the layer-1 setter a bare [X] in the [Some] branch and does not
       typecheck; with a layer-2 class in play it also applied the [#as_x]
       accessor to the option itself. Nothing exercised it: every nullable
       property in the GIRs this generates from also has explicit accessor
       methods, which take the (correct) class_gen_method path, so the first
       property-only one -- GtkPasswordEntry:placeholder-text, via the
       nullable override -- is what surfaced it. *)
    let method_params_expr, value_resolve_expr, impl_wrapper =
      match
        Type_mappings.find_type_mapping_for_gir_type ~ctx prop.prop_type
      with
      | Some { layer2_class = Some class_info; _ } ->
          let class_ref =
            Class_gen_type_resolution.resolve_layer2_class_ref ~ctx
              ~current_layer2_module ~gir_type:prop.prop_type
            |> Option.value
                 ~default:(class_info.class_module ^ "." ^ class_info.class_type)
          in
          if prop.prop_type.nullable then
            ( sprintf ": %s option -> unit " class_ref,
              sprintf "(Option.map (fun v -> v#%s) v)"
                class_info.class_layer1_accessor,
              "fun v -> " )
          else
            ( sprintf ": %s -> unit " class_ref,
              "v#" ^ class_info.class_layer1_accessor,
              "fun v -> " )
      | _ -> ("v", "v", "")
    in
    let impl = sprintf "%s.set_%s obj %s" module_name prop_snake value_resolve_expr in
    sprintf "  method %s %s = %s %s\n" method_name method_params_expr
      impl_wrapper impl
  in
  generate_property_code ~ctx ~seen ~generate_getter ~generate_setter prop

let generate_property_signatures ~ctx ~class_name ~methods ~seen
    ~current_layer2_module ~same_cluster_classes (prop : gir_property) =
  let generate_getter _prop prop_snake =
    (* [resolve_ocaml_type] already appends the [option] for a nullable type
       (and [map_param_sig], which the setter signature below uses, goes
       through it for exactly that reason). Appending a second one here gave
       [string option option] the moment a nullable property reached this
       path. *)
    let ocaml_type =
      Class_gen_type_resolution.resolve_ocaml_type ~ctx ~current_layer2_module
        ~gir_type:prop.prop_type
      |> Option.value ~default:""
    in
    let method_name = prop_snake |> Utils.sanitize_identifier in
    sprintf "    method %s : %s\n" method_name ocaml_type
  in
  let generate_setter _prop prop_snake =
    let ocaml_type =
      map_param_sig ~ctx ~current_layer2_module ~same_cluster_classes
        {
          param_name = prop.prop_name;
          param_type = prop.prop_type;
          direction = Out;
          varargs = false;
          nullable = prop.prop_type.nullable;
          caller_allocates = false;
        }
    in
    let method_name = "set_" ^ prop_snake |> Utils.sanitize_identifier in
    sprintf "    method %s : %s -> unit\n" method_name ocaml_type
  in
  generate_property_code ~ctx ~class_name ~methods ~seen ~generate_getter
    ~generate_setter prop
