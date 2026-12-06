[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Ast = MLate_frontend.Ast

type label = Closure_ast.label

type immexpr = Closure_ast.immexpr =
  | IInt of int (** Integer literal. *)
  | IVar of Ast.name (** Variable reference. *)

type cexpr =
  | CImm of immexpr (** [value] *)
  | CBinop of Ast.binop * immexpr * immexpr (** [left op right] *)
  | CIf of immexpr * aexpr * aexpr (** [if c then t else e] *)
  | CPartialApply of label * immexpr list (** Code with its leading arguments fixed. *)
  | CCall of label * immexpr list (** Direct call with all arguments. *)
  | CApply of immexpr * immexpr (** Apply a function value to one argument. *)

and aexpr =
  | ACExpr of cexpr (** Final computation. *)
  | ALet of Ast.name * cexpr * aexpr (** [let x = value in body] *)

type code_decl =
  { label : label
  ; parameters : Ast.name list (** Capture parameters followed by the source argument. *)
  ; body : aexpr
  }

type binding =
  { name : Ast.name
  ; body : aexpr
  }

type program =
  { functions : code_decl list
  ; bindings : binding list
  }
