[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Anf = MLate_middleend.Anf
module Closure = MLate_middleend.Closure
module Lifting = MLate_middleend.Lambda_lifting
module L = MLate_middleend.Lifted_ast

let error message =
  prerr_endline message;
  exit 1
;;

let normalize source =
  match MLate_frontend.Bottomup.parse source with
  | Error message ->
    Format.eprintf "%a@." MLate_frontend.Bottomup.pp_error message;
    exit 1
  | Ok program ->
    (match Anf.normalize program with
     | Ok program -> program
     | Error message -> error message)
;;

let lift program =
  match Lifting.run program with
  | Ok program -> program
  | Error message -> error message
;;

let check_tree source expected =
  if lift (Closure.run (normalize source)) <> expected
  then error ("Unexpected lifted AST for " ^ source)
;;

let () = check_tree "" { functions = []; bindings = [] }

let () =
  let open L in
  let source = "let make x = fun y -> x - y" in
  check_tree
    source
    { functions =
        [ { label = "cc2"
          ; parameters = [ "cc4"; "anf2" ]
          ; body = ACExpr (CBinop (Minus, IVar "cc4", IVar "anf2"))
          }
        ; { label = "cc0"
          ; parameters = [ "anf1" ]
          ; body = ACExpr (CPartialApply ("cc2", [ IVar "anf1" ]))
          }
        ]
    ; bindings = [ { name = "anf0"; body = ACExpr (CPartialApply ("cc0", [])) } ]
    }
;;

let () =
  let open L in
  let source = "let make x = let rec f n = f (x - n) in f" in
  check_tree
    source
    { functions =
        [ { label = "cc2"
          ; parameters = [ "cc4"; "anf3" ]
          ; body =
              ALet
                ( "anf4"
                , CBinop (Minus, IVar "cc4", IVar "anf3")
                , ACExpr (CCall ("cc2", [ IVar "cc4"; IVar "anf4" ])) )
          }
        ; { label = "cc0"
          ; parameters = [ "anf1" ]
          ; body =
              ALet
                ( "anf2"
                , CPartialApply ("cc2", [ IVar "anf1" ])
                , ACExpr (CImm (IVar "anf2")) )
          }
        ]
    ; bindings = [ { name = "anf0"; body = ACExpr (CPartialApply ("cc0", [])) } ]
    }
;;

let () =
  let open L in
  let source = "let inc x = x + 1 let alias = inc let result = alias 41" in
  check_tree
    source
    { functions =
        [ { label = "cc0"
          ; parameters = [ "anf1" ]
          ; body = ACExpr (CBinop (Plus, IVar "anf1", IInt 1))
          }
        ]
    ; bindings =
        [ { name = "anf0"; body = ACExpr (CPartialApply ("cc0", [])) }
        ; { name = "anf2"; body = ACExpr (CImm (IVar "anf0")) }
        ; { name = "anf3"; body = ACExpr (CCall ("cc0", [ IInt 41 ])) }
        ]
    }
;;
