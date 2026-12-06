[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Lift captures into parameters and rewrite calls; reject malformed capture loads. *)
val run : Closure_ast.program -> (Lifted_ast.program, string) result
