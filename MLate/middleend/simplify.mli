[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Propagate atoms, fold constants and remove unused safe computations. *)
val run : Anf_ast.program -> Anf_ast.program
