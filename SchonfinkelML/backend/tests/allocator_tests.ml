[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open SchonfinkelML_frontend.Common
open SchonfinkelML_backend.Allocator

module Allocation = struct
  open SchonfinkelML_backend.Common

  let register_name reg =
    if reg = S0
    then "s0"
    else (
      match List.find_index (fun known -> known = reg) Allocator.register_pool with
      | Some index -> Printf.sprintf "s%d" (index + 1)
      | None ->
        (match List.find_index (fun known -> known = reg) arg_registers with
         | Some index -> Printf.sprintf "a%d" index
         | None -> "reg"))
  ;;

  let operand = function
    | Phys reg -> register_name reg
    | Spill slot -> Printf.sprintf "spill%d" slot
  ;;

  let pp_map ppf map =
    let entry ppf (var, allocated) = Format.fprintf ppf "%s:%s" var (operand allocated) in
    Format.fprintf
      ppf
      "{@[<hov>%a@]}"
      (Format.pp_print_list ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ") entry)
      (SMap.bindings map)
  ;;

  let pp_spilled ppf spilled =
    Format.pp_print_list
      ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ")
      Format.pp_print_string
      ppf
      (SSet.elements spilled)
  ;;

  let pp_saved ppf saved =
    Format.pp_print_list
      ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ")
      (fun ppf reg -> Format.pp_print_string ppf (register_name reg))
      ppf
      saved
  ;;

  let pp_allocation ppf (allocation : Allocator.allocation) =
    Format.fprintf
      ppf
      "%a spills:[%a] slots:%d saved:[%a]"
      pp_map
      allocation.map
      pp_spilled
      allocation.spilled
      allocation.slots
      pp_saved
      allocation.saved
  ;;

  let test_program (program : Allocator.program) =
    let scope name allocation = Format.printf "%s: %a@." name pp_allocation allocation in
    scope "global" program.global;
    SMap.iter scope program.functions
  ;;

  let test expr = Anf.create_anf expr |> Allocator.allocate_program |> test_program
end

module Test = struct
  let test_expr expr =
    let aux =
      Anf.create_anf expr |> Allocator.block_of_anf |> Allocator.fixpoint_liveness
    in
    Format.printf "%a\n" Allocator.pp aux
  ;;

  let%expect_test "" =
    test_expr
      (elet
         "foo"
         (eapp (eident "f") (eident "x"))
         (elet "bar" (eapp (eident "foo") (eident "y")) (eadd (eident "bar") (econsti 3))));
    [%expect
      {|
      [Entry: In: {f, x, y}; Out: {foo, y}; Use: {f, x}; Def: {foo}
      ; Name: foo; Expr:
      (f x) ->
      [Entry: In: {foo, y}; Out: {bar}; Use: {foo, y}; Def: {bar}
      ; Name: bar; Expr:
      (foo y) ->
      Entry: In: {bar}; Out: {}; Use: {bar}; Def: {}
      ; Expr: bar + 3
      |}]
  ;;

  let%expect_test "" =
    test_expr
      (elet
         "foo"
         (eif (eeq (eident "x") (eident "y")) (eident "x") (eident "y"))
         (eadd (eident "foo") (econsti 3)));
    [%expect
      {|
      [Entry: In: {x, y}; Out: {foo}; Use: {x, y}; Def: {foo}
      ; Name: foo; Expr:
      let v1 = x = y in if v1 then x else y ->
      Entry: In: {foo}; Out: {}; Use: {
      foo}; Def: {}
      ; Expr: foo + 3
      |}]
  ;;

  let%expect_test "" =
    test_expr
      (elet
         "foo"
         (eif
            (eeq (eident "x") (eident "y"))
            (eident "x")
            (eif (eeq (eident "x") (eident "y")) (eident "x") (eident "y")))
         (eadd (eident "foo") (econsti 3)));
    [%expect
      {|
      [Entry: In: {x, y}; Out: {foo}; Use: {x, y}; Def: {foo}
      ; Name: foo; Expr:
      let v1 = x = y in if v1 then x else let v2 = x = y in if v2 then x else y ->
      Entry: In: {
      foo}; Out: {}; Use: {foo}; Def: {}
      ; Expr: foo + 3
      |}]
  ;;

  let%expect_test "" =
    test_expr
      (eif
         (elt (eident "a") (eident "b"))
         (elet
            "foo"
            (eif
               (elt (eident "c") (eident "d"))
               (eadd (econsti 1) (econsti 2))
               (eadd (eident "a") (econsti 2)))
            (eident "foo"))
         (elet
            "bar"
            (eif
               (elt (eident "d") (eident "c"))
               (eadd (econsti 1) (eident "a"))
               (eadd (eident "b") (econsti 2)))
            (eident "bar")));
    [%expect
      {|
      [Entry: In: {a, b, c, d}; Out: {a, b, c, d, v1}; Use: {a, b}; Def: {v1}
      ; Name: v1; Expr:
      a < b ->
      Entry: In: {a, b, c, d, v1}; Out: {a, b, c, d}; Use: {v1}; Def: {
      }
      ; Expr: v1 Then:
      [Entry: In: {a, c, d}; Out: {foo}; Use: {a, c, d}; Def: {
      foo}
      ; Name: foo; Expr: let v2 = c < d in if v2 then 1 + 2 else a + 2 ->
      Entry: In: {
      foo}; Out: {}; Use: {foo}; Def: {}
      ; Expr: foo
      ; Else:
      [Entry: In: {
      a, b, c, d}; Out: {bar}; Use: {a, b, c, d}; Def: {bar}
      ; Name: bar; Expr:
      let v3 = d < c in if v3 then 1 + a else b + 2 ->
      Entry: In: {bar}; Out: {
      }; Use: {bar}; Def: {}
      ; Expr: bar
      |}]
  ;;

  let%expect_test "a spill slot is reused after the spilled variable dies" =
    let definitions names body =
      List.fold_right
        (fun (i, var) acc -> elet var (econsti i) acc)
        (List.mapi (fun i var -> i, var) names)
        body
    in
    let names prefix = List.init 14 (fun i -> Printf.sprintf "%s%02d" prefix i) in
    let call names =
      List.fold_left (fun acc var -> eapp acc (eident var)) (eident "f") names
    in
    Allocation.test
      (definitions
         (names "a")
         (elet "first" (call (names "a")) (definitions (names "b") (call (names "b")))));
    [%expect
      {|
      global: {a00:s1, a01:s2, a02:s3, a03:s4, a04:s5, a05:s6, a06:s7, a07:s8,
               a08:s9, a09:s10, a10:s11, a11:spill0, a12:spill1, a13:spill2,
               b00:s1, b01:s2, b02:s3, b03:s4, b04:s5, b05:s6, b06:s7, b07:s8,
               b08:s9, b09:s10, b10:s11, b11:spill0, b12:spill1, b13:spill2,
               first:s1} spills:[a11, a12, a13, b11, b12, b13] slots:3 saved:[s1,
      s2, s3, s4, s5, s6, s7, s8, s9, s10,
      s11]
      |}]
  ;;

  let%expect_test "nothing lives across an if, so both branches use s0" =
    Allocation.test
      (eif
         (elt (eident "u") (eident "v"))
         (elet "p" (eadd (eident "x") (econsti 1)) (eident "p"))
         (elet "q" (eadd (eident "y") (econsti 2)) (eident "q")));
    [%expect {| global: {p:s1, q:s1, v1:s1} spills:[] slots:0 saved:[s1] |}]
  ;;

  let%expect_test "an unused variable gives its operand back" =
    Allocation.test
      (elet
         "a"
         (eadd (eident "x") (econsti 1))
         (elet "b" (eadd (eident "y") (econsti 1)) (eadd (eident "b") (econsti 1))));
    [%expect {| global: {a:s1, b:s1} spills:[] slots:0 saved:[s1] |}]
  ;;

  let%expect_test "a nested function is a region of its own" =
    Allocation.test
      (eletrec
         "f"
         (elambda
            "x"
            (eletrec "g" (elambda "y" (eident "y")) (eapp (eident "g") (eident "x"))))
         (eapp (eident "f") (econsti 1)));
    [%expect
      {|
      global: {} spills:[] slots:0 saved:[]
      f: {x:a0} spills:[] slots:0 saved:[]
      g: {y:a0} spills:[] slots:0 saved:[]
      |}]
  ;;

  let%expect_test "a definition reuses the operand that dies in its own node" =
    Allocation.test
      (elet
         "a"
         (eadd (eident "x") (econsti 1))
         (elet "b" (eadd (eident "a") (econsti 1)) (eadd (eident "b") (econsti 1))));
    [%expect {| global: {a:s1, b:s1} spills:[] slots:0 saved:[s1] |}]
  ;;

  let%expect_test "parameters stay in a0..a7 and do not take the pool" =
    Allocation.test
      (eletrec
         "f"
         (elambda
            "a"
            (elambda
               "b"
               (elet "c" (eadd (eident "a") (eident "b")) (eadd (eident "c") (econsti 1)))))
         (eapp (eapp (eident "f") (econsti 1)) (econsti 2)));
    [%expect
      {|
      global: {} spills:[] slots:0 saved:[]
      f: {a:a0, b:a1, c:s1} spills:[] slots:0 saved:[s1]
      |}]
  ;;

  let%expect_test "a variable live only in the else branch keeps its operand" =
    Allocation.test
      (elet
         "a"
         (eadd (eident "x") (econsti 1))
         (eif
            (elt (eident "u") (eident "v"))
            (elet "p" (eadd (eident "a") (econsti 1)) (eident "p"))
            (elet "q" (eadd (eident "a") (econsti 2)) (eident "q"))));
    [%expect
      {|
      global: {a:s1, p:s2, q:s1, v1:s2} spills:[] slots:0 saved:[s1,
      s2]
      |}]
  ;;

  let%expect_test "what does not fit into the pool is spilled" =
    let variables = List.init 14 (fun i -> Printf.sprintf "x%02d" i) in
    let body =
      List.fold_left (fun acc var -> eapp acc (eident var)) (eident "f") variables
    in
    let expr =
      List.fold_right
        (fun (i, var) acc -> elet var (econsti i) acc)
        (List.mapi (fun i var -> i, var) variables)
        body
    in
    Allocation.test expr;
    [%expect
      {|
      global: {x00:s1, x01:s2, x02:s3, x03:s4, x04:s5, x05:s6, x06:s7, x07:s8,
               x08:s9, x09:s10, x10:s11, x11:spill0, x12:spill1, x13:spill2} spills:[x11,
      x12, x13] slots:3 saved:[s1, s2, s3, s4, s5, s6, s7, s8, s9, s10,
      s11]
      |}]
  ;;

  let%expect_test "the cps factorial: _start and every lambda are separate regions" =
    let expr =
      Top_down.Parser.parse_expr
        "let rec fack n k = if n = 0 then k 1 else fack (n - 1) (fun v -> k (n * v)) in\n\
         let n = fack 5 (fun x -> x) in\n\
         print_int n"
      |> Result.get_ok
      |> SchonfinkelML_middleend.Closure_conversion.closure_convert
      |> SchonfinkelML_middleend.Lambda_lifting.lift
      |> Anf.create_anf
    in
    let program = Allocator.allocate_program expr in
    Allocation.test_program program;
    [%expect
      {|
      global: {n_1:s1} spills:[] slots:0 saved:[s1]
      fack: {k:a1, n:a0, v2:s1, v3:s1, v4:s2} spills:[] slots:0 saved:[s1,
      s2]
      lift1: {k:a0, n:a1, v:a2, v1:s1} spills:[] slots:0 saved:[s1]
      lift2: {x:a0} spills:[] slots:0 saved:[]
      |}]
  ;;
end
