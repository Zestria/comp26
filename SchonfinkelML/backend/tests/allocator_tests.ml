open SchonfinkelML_frontend.Common
open SchonfinkelML_backend.Allocator

module Allocation = struct
  open SchonfinkelML_backend.Common

  let operand = function
    | Phys reg ->
      (match List.find_index (fun known -> known = reg) arg_registers with
       | Some index -> Printf.sprintf "a%d" index
       | None ->
         (match List.find_index (fun known -> known = reg) Allocator.register_pool with
          | Some index -> Printf.sprintf "s%d" index
          | None -> "phys"))
    | Virt n -> Printf.sprintf "v%d" n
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

  let test expr =
    let allocated =
      Anf.create_anf expr |> fun anf -> Allocator.allocate_registers anf SMap.empty
    in
    Format.printf "%a@." pp_map allocated
  ;;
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
      {a00:s0, a01:s1, a02:s2, a03:s3, a04:s4, a05:s5, a06:s6, a07:s7, a08:s8,
       a09:s9, a10:s10, a11:s11, a12:spill0, a13:spill1, b00:s0, b01:s1, b02:s2,
       b03:s3, b04:s4, b05:s5, b06:s6, b07:s7, b08:s8, b09:s9, b10:s10, b11:s11,
       b12:spill0, b13:spill1, first:s0}
      |}]
  ;;

  let%expect_test "nothing lives across an if, so both branches use s0" =
    Allocation.test
      (eif
         (elt (eident "u") (eident "v"))
         (elet "p" (eadd (eident "x") (econsti 1)) (eident "p"))
         (elet "q" (eadd (eident "y") (econsti 2)) (eident "q")));
    [%expect {| {p:s0, q:s0, v1:s0} |}]
  ;;

  let%expect_test "an unused variable gives its operand back" =
    Allocation.test
      (elet
         "a"
         (eadd (eident "x") (econsti 1))
         (elet "b" (eadd (eident "y") (econsti 1)) (eadd (eident "b") (econsti 1))));
    [%expect {| {a:s0, b:s0} |}]
  ;;

  let%expect_test "a nested function is a region of its own" =
    Allocation.test
      (eletrec
         "f"
         (elambda
            "x"
            (eletrec "g" (elambda "y" (eident "y")) (eapp (eident "g") (eident "x"))))
         (eapp (eident "f") (econsti 1)));
    [%expect {| {x:a0, y:a0} |}]
  ;;

  let%expect_test "a definition reuses the operand that dies in its own node" =
    Allocation.test
      (elet
         "a"
         (eadd (eident "x") (econsti 1))
         (elet "b" (eadd (eident "a") (econsti 1)) (eadd (eident "b") (econsti 1))));
    [%expect {| {a:s0, b:s0} |}]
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
    [%expect {| {a:a0, b:a1, c:s0} |}]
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
    [%expect {| {a:s0, p:s1, q:s0, v1:s1} |}]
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
      {x00:s0, x01:s1, x02:s2, x03:s3, x04:s4, x05:s5, x06:s6, x07:s7, x08:s8,
       x09:s9, x10:s10, x11:s11, x12:spill0, x13:spill1}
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
    let map = Allocator.allocate_registers expr SMap.empty in
    Format.printf "%a@." Allocation.pp_map map;
    [%expect {| {k:a1, n:a0, n_1:s0, v:a2, v1:s0, v2:s0, v3:s0, v4:s1, x:a0} |}]
  ;;
end
