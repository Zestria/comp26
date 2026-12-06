[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Ast = MLate_frontend.Ast

type label = string

type immexpr = Anf_ast.immexpr =
  | IInt of int (** Integer literal. *)
  | IVar of Ast.name (** Variable reference. *)

type cexpr =
  | CImm of immexpr (** [value] *)
  | CBinop of Ast.binop * immexpr * immexpr (** [left op right] *)
  | CIf of immexpr * aexpr * aexpr (** [if c then t else e] *)
  | CMakeClosure of label * immexpr list (** Code label and ordered captures. *)
  | CGetCapture of immexpr * int (** Read a capture by zero-based index. *)
  | CCallClosure of immexpr * immexpr (** Call a closure with one argument. *)

and aexpr =
  | ACExpr of cexpr (** Final computation. *)
  | ALet of Ast.name * cexpr * aexpr (** [let x = value in body] *)
  | ALetCode of code_decl * aexpr (** Local code declaration and its continuation. *)

and code_decl =
  { label : label
  ; self : Ast.name (** Current closure, also used for recursion. *)
  ; parameter : Ast.name
  ; body : aexpr
  }

type binding =
  { name : Ast.name
  ; body : aexpr
  }

type program = binding list
