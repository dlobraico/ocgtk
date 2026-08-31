(** Regression test for by-value record out-parameters copying out of the
    C stack frame they were filled in.

    Every graphene out-parameter stub used to wrap the ADDRESS of a C
    stack local through an adopting converter: the OCaml value pointed
    into a frame [CAMLreturn] had already destroyed, so the first reads
    happened to work (stack-layout luck) and any later ocgtk call could
    trash them — bonsai_gtk's live_input canary read a width of 320, made
    one more call into the binding, and read 0. The finalizer then
    g_boxed_free'd stack memory on collection.

    The fixed stubs g_boxed_copy the local on the way out, so the value
    is heap-owned and immortal until the GC drops it. These cases pin
    exactly the failure mode: read a rectangle produced through an
    out-parameter, hammer the C stack with more calls into the binding,
    collect, and read it again — every field must still be what it was.

    Graphene needs no display, so nothing here skips. *)

open Alcotest
module Rect = Ocgtk_graphene.Graphene.Wrappers.Rect
module Quad = Ocgtk_graphene.Graphene.Wrappers.Quad

(* The only OCaml-reachable source of a *fresh* rect is itself an
   out-parameter ([Quad.bounds]); [Rect.init] then returns an owned copy
   with known coordinates (borrowed record return: g_boxed_copy'd). *)
let make_rect ~x ~y ~w ~h =
  let scratch = Quad.bounds (Quad.alloc ()) in
  Rect.init scratch x y w h

let check_rect label r ~x ~y ~w ~h =
  check (float 0.001) (label ^ ": x") x (Rect.get_x r);
  check (float 0.001) (label ^ ": y") y (Rect.get_y r);
  check (float 0.001) (label ^ ": width") w (Rect.get_width r);
  check (float 0.001) (label ^ ": height") h (Rect.get_height r)

(* A pile of graphene calls whose only job is to reuse (and overwrite)
   the C stack frames the broken stubs left their out-parameters in. *)
let trash_the_c_stack () =
  for _ = 1 to 50 do
    let r = make_rect ~x:777. ~y:888. ~w:999. ~h:111. in
    ignore (Rect.union r (Rect.inset r 1. 1.));
    ignore (Rect.intersection r r)
  done

let test_union_out_param_survives () =
  let a = make_rect ~x:0. ~y:0. ~w:100. ~h:50. in
  let b = make_rect ~x:200. ~y:20. ~w:120. ~h:40. in
  (* graphene_rect_union fills a stack out-parameter. *)
  let u = Rect.union a b in
  check_rect "union, read immediately" u ~x:0. ~y:0. ~w:320. ~h:60.;
  trash_the_c_stack ();
  Gc.full_major ();
  (* The reads that used to come back as garbage (the 320 -> 0 canary). *)
  check_rect "union, read after 150 more calls and a major GC" u ~x:0. ~y:0.
    ~w:320. ~h:60.

let test_out_param_survives_its_maker () =
  (* Same shape through a bool * rect tuple return
     (graphene_rect_intersection), whose out-parameter shares the stub's
     frame with the tuple allocation. *)
  let a = make_rect ~x:0. ~y:0. ~w:100. ~h:100. in
  let b = make_rect ~x:60. ~y:70. ~w:100. ~h:100. in
  let hit, inter = Rect.intersection a b in
  check bool "rectangles intersect" true hit;
  trash_the_c_stack ();
  Gc.full_major ();
  check_rect "intersection out-param after the onslaught" inter ~x:60. ~y:70.
    ~w:40. ~h:30.

let test_many_out_params_all_distinct () =
  (* 100 rects from 100 stub invocations: with the broken stubs many of
     these shared one recycled stack slot, so they could not all hold
     their own values. *)
  let rects =
    List.init 100 (fun i ->
        let w = float_of_int (i + 1) in
        let r = make_rect ~x:0. ~y:0. ~w ~h:10. in
        Rect.union r r)
  in
  Gc.full_major ();
  List.iteri
    (fun i r ->
      check
        (float 0.001)
        (Printf.sprintf "rect %d keeps its own width" i)
        (float_of_int (i + 1))
        (Rect.get_width r))
    rects

module Vec2 = Ocgtk_graphene.Graphene.Wrappers.Vec2

let test_vertices_array_out_param_survives () =
  (* The ARRAY out-param class (fix round 1): graphene_rect_get_vertices
     fills a fixed-size C stack array (`graphene_vec2_t out1[4];`) and the
     old stub wrapped [&out1[i]] — four read-after-return values whose
     finalizers would g_boxed_free stack memory. The fixed stub copies
     each element out. *)
  let r = make_rect ~x:0. ~y:0. ~w:320. ~h:60. in
  let vertices = Rect.get_vertices r in
  check int "four vertices" 4 (Array.length vertices);
  let read () =
    let xs =
      Array.to_list vertices |> List.map Vec2.get_x |> List.sort compare
    in
    let ys =
      Array.to_list vertices |> List.map Vec2.get_y |> List.sort compare
    in
    (xs, ys)
  in
  let xs0, ys0 = read () in
  check
    (list (float 0.001))
    "vertex xs are the rect's edges" [ 0.; 0.; 320.; 320. ] xs0;
  check
    (list (float 0.001))
    "vertex ys are the rect's edges" [ 0.; 0.; 60.; 60. ] ys0;
  trash_the_c_stack ();
  Gc.full_major ();
  let xs1, ys1 = read () in
  check (list (float 0.001)) "xs survive 150 more calls and a major GC" xs0 xs1;
  check (list (float 0.001)) "ys survive too" ys0 ys1

let () =
  run "Record out-param copy-out"
    [
      ( "graphene out-parameters",
        [
          test_case "union survives later calls and a GC" `Quick
            test_union_out_param_survives;
          test_case "tuple-returned out-param survives" `Quick
            test_out_param_survives_its_maker;
          test_case "100 out-params keep 100 distinct values" `Quick
            test_many_out_params_all_distinct;
          test_case "get_vertices array elements survive" `Quick
            test_vertices_array_out_param_survives;
        ] );
    ]
