[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open SchonfinkelML_frontend.Common
module Validate = SchonfinkelML_frontend.Validate

let accepts expr =
  match Validate.check expr with
  | Ok () -> true
  | Error _ -> false
;;

let rejects expr =
  match Validate.check expr with
  | Ok () -> false
  | Error _ -> true
;;

let%test "self-reference without rec is rejected" =
  rejects (elet "f" (eapp (Ident "f") (econsti 1)) (Ident "f"))
;;

let%test "direct self-reference without rec is rejected" =
  rejects (elet "loop" (eapp (Ident "loop") eunit) eunit)
;;

let%test "recursive binding is accepted" =
  accepts (eletrec "f" (elambda "x" (eapp (Ident "f") (Ident "x"))) (Ident "f"))
;;

let%test "direct recursive binding is accepted" =
  accepts (eletrec "loop" (eapp (Ident "loop") eunit) eunit)
;;

let%test "parameter shadows the binding" =
  accepts (elet "f" (elambda "f" (eapp (Ident "f") (econsti 1))) (Ident "f"))
;;

let%test "inner let shadows the binding" =
  accepts (elet "f" (elet "f" (econsti 1) (Ident "f")) (Ident "f"))
;;

let%test "outer binding is not self-recursion" =
  accepts (elet "f" (econsti 1) (elet "g" (eapp (Ident "f") (econsti 1)) (Ident "g")))
;;

let%test "self-reference in a nested lambda is rejected" =
  rejects (elet "f" (elambda "x" (eapp (Ident "f") (Ident "x"))) (Ident "f"))
;;

let%test "self-reference in an if branch is rejected" =
  rejects (elet "f" (eif (Ident "x") (eapp (Ident "f") eunit) eunit) eunit)
;;

let%test "builtin is not treated as a binding" =
  accepts (elet "print_int" (eapp (Ident "print_int") (econsti 1)) (Ident "print_int"))
;;

let%test "explicit global is accepted" =
  match Validate.check ~globals:[ "f" ] (elet "f" (eapp (Ident "f") eunit) eunit) with
  | Ok () -> true
  | Error _ -> false
;;

let%test "error reports the offending name" =
  match Validate.check (elet "loop" (eapp (Ident "loop") eunit) eunit) with
  | Error (Validate.Recursive_use_without_rec "loop") -> true
  | _ -> false
;;

let%test "factorial without rec is rejected" =
  (* let fact n = if n <= 1 then 1 else n * fact (n - 1) *)
  let fact_body =
    elambda
      "n"
      (eif
         (elte (Ident "n") (econsti 1))
         (econsti 1)
         (emul (Ident "n") (eapp (Ident "fact") (esub (Ident "n") (econsti 1)))))
  in
  rejects (elet "fact" fact_body (Ident "fact"))
;;

let%test "factorial with rec is accepted" =
  let fact_body =
    elambda
      "n"
      (eif
         (elte (Ident "n") (econsti 1))
         (econsti 1)
         (emul (Ident "n") (eapp (Ident "fact") (esub (Ident "n") (econsti 1)))))
  in
  accepts (eletrec "fact" fact_body (Ident "fact"))
;;

let%test "fibonacci without rec is rejected" =
  (* let fib n = if n <= 1 then n else fib (n - 1) + fib (n - 2) *)
  let fib_body =
    elambda
      "n"
      (eif
         (elte (Ident "n") (econsti 1))
         (Ident "n")
         (eadd
            (eapp (Ident "fib") (esub (Ident "n") (econsti 1)))
            (eapp (Ident "fib") (esub (Ident "n") (econsti 2)))))
  in
  rejects (elet "fib" fib_body (Ident "fib"))
;;

let%test "CPS factorial without rec is rejected" =
  (* let fact_cps n k = if n <= 1 then k 1 else fact_cps (n - 1) (fun r -> k (n * r)) *)
  let fact_cps_body =
    elambda
      "n"
      (elambda
         "k"
         (eif
            (elte (Ident "n") (econsti 1))
            (eapp (Ident "k") (econsti 1))
            (eapp
               (eapp (Ident "fact_cps") (esub (Ident "n") (econsti 1)))
               (elambda "r" (eapp (Ident "k") (emul (Ident "n") (Ident "r")))))))
  in
  rejects (elet "fact_cps" fact_cps_body (Ident "fact_cps"))
;;
