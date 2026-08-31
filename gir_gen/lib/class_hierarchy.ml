(* Class ancestry queries within a namespace's class list. *)

open StdLabels
open Types

(* Guards against a malformed cyclic parent chain. *)
let max_walk_depth = 32

(* True when [cls] descends from GObject.InitiallyUnowned — the one class
   family whose constructors return FLOATING references that a wrapper
   must g_object_ref_sink to own. GObject ships no GIR in this checkout,
   so the chain always ends at a qualified "GObject.*" parent name;
   same-namespace ancestors are resolved through [classes]. *)
let is_initially_unowned ~(classes : gir_class list) (cls : gir_class) =
  let rec walk depth (cls : gir_class) =
    if depth > max_walk_depth then false
    else
      match cls.parent with
      | Some "GObject.InitiallyUnowned" -> true
      | Some parent_name -> (
          match
            List.find_opt classes ~f:(fun (c : gir_class) ->
                String.equal c.class_name parent_name)
          with
          | Some parent -> walk (depth + 1) parent
          | None -> false)
      | None -> false
  in
  walk 0 cls
