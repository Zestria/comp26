[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open Common

(** A non-recursive binding whose right-hand side uses the bound name. *)
type error = Recursive_use_without_rec of string

(** [check ?globals expr] verifies that every recursive use of a binding is
    covered by [let rec].  Names in [globals] are treated as already bound and
    are never reported. *)
val check : ?globals:string list -> expr -> (unit, error) result

val pp_error : Format.formatter -> error -> unit
