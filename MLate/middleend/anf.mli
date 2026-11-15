[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Build ANF with unique names and left-to-right evaluation. *)
val normalize : MLate_frontend.Ast.program -> (Anf_ast.program, string) result

(** Normalize and simplify ANF. *)
val run : MLate_frontend.Ast.program -> (Anf_ast.program, string) result
