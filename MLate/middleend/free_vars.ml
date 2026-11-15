[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Ast = MLate_frontend.Ast
module Names = Set.Make (String)
open Anf_ast

let atom = function
  | IInt _ -> Names.empty
  | IVar name -> Names.singleton name
;;

let rec computation = function
  | CImm value -> atom value
  | CBinop (_, left, right) | CApp (left, right) -> Names.union (atom left) (atom right)
  | CFun (parameter, body) -> Names.remove parameter (expression body)
  | CIf (condition, yes, no) ->
    Names.union (atom condition) (Names.union (expression yes) (expression no))

and expression = function
  | ACExpr value -> computation value
  | ALet (flag, name, value, body) ->
    let used = computation value in
    let used = if flag = Ast.Rec then Names.remove name used else used in
    Names.union used (Names.remove name (expression body))
;;
