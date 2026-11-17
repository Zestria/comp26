open SchonfinkelML_frontend.Common
open SchonfinkelML_backend.Allocator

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
end
