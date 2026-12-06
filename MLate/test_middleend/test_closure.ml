[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Anf = MLate_middleend.Anf
module Bottomup = MLate_frontend.Bottomup
module Closure = MLate_middleend.Closure
open MLate_middleend.Closure_ast

let check ?(globals = []) source expected =
  let ast =
    match Bottomup.parse source with
    | Ok ast -> ast
    | Error error ->
      Format.eprintf "Could not parse %S: %a@." source Bottomup.pp_error error;
      exit 1
  in
  let anf =
    match Anf.run ast with
    | Ok anf -> anf
    | Error message ->
      Format.eprintf "Could not normalize %S: %s@." source message;
      exit 1
  in
  if Closure.run ~globals anf <> expected
  then (
    Format.eprintf "Unexpected closure AST for %S@." source;
    exit 1)
;;

let () = check "" []

let () =
  let source = "let make x = fun y -> x - y" in
  let subtract =
    { label = "cc2"
    ; self = "cc3"
    ; parameter = "anf2"
    ; body =
        ALet
          ( "cc4"
          , CGetCapture (IVar "cc3", 0)
          , ACExpr (CBinop (Minus, IVar "cc4", IVar "anf2")) )
    }
  in
  let make =
    { label = "cc0"
    ; self = "cc1"
    ; parameter = "anf1"
    ; body = ALetCode (subtract, ACExpr (CMakeClosure ("cc2", [ IVar "anf1" ])))
    }
  in
  check
    source
    [ { name = "anf0"; body = ALetCode (make, ACExpr (CMakeClosure ("cc0", []))) } ]
;;

let () =
  let source = "let choose n = if n then fun x -> x + 1 else fun x -> x - 1" in
  let increment =
    { label = "cc2"
    ; self = "cc3"
    ; parameter = "anf2"
    ; body = ACExpr (CBinop (Plus, IVar "anf2", IInt 1))
    }
  in
  let decrement =
    { label = "cc4"
    ; self = "cc5"
    ; parameter = "anf3"
    ; body = ACExpr (CBinop (Minus, IVar "anf3", IInt 1))
    }
  in
  let choose =
    { label = "cc0"
    ; self = "cc1"
    ; parameter = "anf1"
    ; body =
        ACExpr
          (CIf
             ( IVar "anf1"
             , ALetCode (increment, ACExpr (CMakeClosure ("cc2", [])))
             , ALetCode (decrement, ACExpr (CMakeClosure ("cc4", []))) ))
    }
  in
  check
    source
    [ { name = "anf0"; body = ALetCode (choose, ACExpr (CMakeClosure ("cc0", []))) } ]
;;

let () =
  let source = "let rec f x = apply f" in
  let code =
    { label = "cc0"
    ; self = "cc1"
    ; parameter = "anf1"
    ; body = ACExpr (CCallClosure (IVar "apply", IVar "cc1"))
    }
  in
  check
    ~globals:[ "apply" ]
    source
    [ { name = "anf0"; body = ALetCode (code, ACExpr (CMakeClosure ("cc0", []))) } ]
;;

let () =
  let source = "let f x = global + x" in
  let code =
    { label = "cc0"
    ; self = "cc1"
    ; parameter = "anf1"
    ; body = ACExpr (CBinop (Plus, IVar "global", IVar "anf1"))
    }
  in
  check
    ~globals:[ "global" ]
    source
    [ { name = "anf0"; body = ALetCode (code, ACExpr (CMakeClosure ("cc0", []))) } ]
;;
