[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Generate RV64 assembly for a lifted program. *)
val generate : MLate_middleend.Lifted_ast.program -> (string, string) result
