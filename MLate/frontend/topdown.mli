[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

val parse_with
  :  glued_keywords:bool
  -> string
  -> (Ast.program, [ `Parsing_error of string ]) result


val parse : string -> (Ast.program, [ `Parsing_error of string ]) result
