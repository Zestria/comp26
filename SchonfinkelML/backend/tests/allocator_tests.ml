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
         (elet "bar" (eapp (eident "foo") (eident "y")) (eadd (eident "bar") (econsti 3))))
  ;;

  let%expect_test "" =
    test_expr
      (elet
         "foo"
         (eif (eeq (eident "x") (eident "y")) (eident "x") (eident "y"))
         (eadd (eident "foo") (econsti 3)))
  ;;

  let%expect_test "" =
    test_expr
      (elet
         "foo"
         (eif
            (eeq (eident "x") (eident "y"))
            (eident "x")
            (eif (eeq (eident "x") (eident "y")) (eident "x") (eident "y")))
         (eadd (eident "foo") (econsti 3)))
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
            (eident "bar")))
  ;;
end
