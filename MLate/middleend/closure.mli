[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Build closures with local code; [globals] are accessed without captures. *)
val run : ?globals:string list -> Anf_ast.program -> Closure_ast.program
