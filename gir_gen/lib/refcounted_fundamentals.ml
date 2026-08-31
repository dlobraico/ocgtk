(* Ref-counted fundamentals — GTypeInstance hierarchies that are NOT
   GObjects.

   The bundled GIRs mark three hierarchy roots glib:fundamental="1" with
   their own glib:ref-func/unref-func — Gtk.Expression, Gsk.RenderNode and
   Gdk.Event — plus Gtk.ParamSpecExpression, whose parent GObject.ParamSpec
   is itself a ref-counted non-GObject fundamental (no GObject GIR ships in
   the checkout, so it is keyed by its own c_type). Everything the generic
   class path does to these — g_object_ref on a transfer-full in-param,
   g_object_ref_sink on a borrowed return, finalize via
   g_object_unref(G_OBJECT(ptr)) — is an invalid cast: they need their own
   ref/unref, typed against the ROOT C type.

   The table is checked against the whole ancestry, so the 30-odd
   subclasses (render nodes, expression kinds, event kinds) resolve to
   their root's functions. Re-audit when a GIR is re-vendored:
     grep 'glib:fundamental="1"' gir/*.gir  *)

open StdLabels
open Types

let roots : (string * refcounted_fundamental) list =
  [
    ( "GtkExpression",
      {
        rf_root_c_type = "GtkExpression";
        rf_ref_fn = "gtk_expression_ref";
        rf_unref_fn = "gtk_expression_unref";
      } );
    ( "GskRenderNode",
      {
        rf_root_c_type = "GskRenderNode";
        rf_ref_fn = "gsk_render_node_ref";
        rf_unref_fn = "gsk_render_node_unref";
      } );
    ( "GdkEvent",
      {
        rf_root_c_type = "GdkEvent";
        rf_ref_fn = "gdk_event_ref";
        rf_unref_fn = "gdk_event_unref";
      } );
    (* Parent is GObject.ParamSpec — outside the bundled GIRs, so the walk
       cannot reach a marked root; keyed directly. *)
    ( "GtkParamSpecExpression",
      {
        rf_root_c_type = "GParamSpec";
        rf_ref_fn = "g_param_spec_ref";
        rf_unref_fn = "g_param_spec_unref";
      } );
  ]

let of_c_type c_type = List.assoc_opt c_type roots

(* Ancestry is walked by name within one namespace's class list (the GIR
   spells same-namespace parents unqualified). A qualified or unknown
   parent ends the walk — the only cross-namespace ancestor that matters,
   GObject.ParamSpec, is covered by the keyed-by-own-c_type entry above.
   [depth] guards against a malformed cyclic parent chain. *)
let max_walk_depth = 32

let of_class ~(classes : gir_class list) (cls : gir_class) :
    refcounted_fundamental option =
  let rec walk depth (cls : gir_class) =
    if depth > max_walk_depth then None
    else
      match of_c_type cls.c_type with
      | Some info -> Some info
      | None -> (
          match cls.parent with
          | None -> None
          | Some parent_name -> (
              match
                List.find_opt classes ~f:(fun (c : gir_class) ->
                    String.equal c.class_name parent_name)
              with
              | Some parent -> walk (depth + 1) parent
              | None -> None))
  in
  walk 0 cls

let of_cross_ref ~(entities : cross_reference_entity StringMap.t)
    (cr : cross_reference_entity) : refcounted_fundamental option =
  let rec walk depth (cr : cross_reference_entity) =
    if depth > max_walk_depth then None
    else
      match of_c_type cr.cr_c_type with
      | Some info -> Some info
      | None -> (
          match cr.cr_type with
          | Crt_Class { parent = Some parent_name; _ } -> (
              match StringMap.find_opt parent_name entities with
              | Some parent -> walk (depth + 1) parent
              | None -> None)
          | Crt_Class { parent = None; _ }
          | Crt_Interface | Crt_Record _ | Crt_Enum | Crt_Bitfield
          | Crt_Constant ->
              None)
  in
  walk 0 cr
