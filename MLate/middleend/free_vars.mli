[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Names : Set.S with type elt = string and type t = Set.Make(String).t

(** Free names in an immediate value. *)
val atom : Anf_ast.immexpr -> Names.t

(** Free names in a computation. *)
val computation : Anf_ast.cexpr -> Names.t

(** Free names in an ANF expression. *)
val expression : Anf_ast.aexpr -> Names.t
