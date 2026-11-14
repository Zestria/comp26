[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

exception Error of string

(** Read one token, raising [Error] on malformed input. *)
val token : Lexing.lexbuf -> Parser.token
