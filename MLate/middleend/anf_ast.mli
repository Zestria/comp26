[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Ast = MLate_frontend.Ast

type immexpr =
  | IInt of int (** Integer literal. *)
  | IVar of Ast.name (** Variable reference. *)

type cexpr =
  | CImm of immexpr (** [value] *)
  | CBinop of Ast.binop * immexpr * immexpr (** [left op right] *)
  | CApp of immexpr * immexpr (** [f arg] *)
  | CFun of Ast.name * aexpr (** [fun x -> body] *)
  | CIf of immexpr * aexpr * aexpr (** [if c then t else e] *)

and aexpr =
  | ACExpr of cexpr (** Final computation. *)
  | ALet of Ast.rec_flag * Ast.name * cexpr * aexpr (** [let [rec] x = v in e] *)

type binding =
  { flag : Ast.rec_flag
  ; name : Ast.name
  ; body : aexpr
  }

type program = binding list
