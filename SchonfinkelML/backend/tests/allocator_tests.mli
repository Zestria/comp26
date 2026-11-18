[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Allocation : sig
  val register_name : SchonfinkelML_backend.Common.reg -> string
  val operand : SchonfinkelML_backend.Common.operand -> string

  val pp_map
    :  Format.formatter
    -> SchonfinkelML_backend.Common.operand SchonfinkelML_backend.Allocator.SMap.t
    -> unit

  val pp_spilled : Format.formatter -> SchonfinkelML_backend.Allocator.SSet.t -> unit
  val pp_saved : Format.formatter -> SchonfinkelML_backend.Common.reg list -> unit

  val pp_allocation
    :  Format.formatter
    -> SchonfinkelML_backend.Allocator.Allocator.allocation
    -> unit

  val test_program : SchonfinkelML_backend.Allocator.Allocator.program -> unit
  val test : SchonfinkelML_frontend.Common.expr -> unit
end

module Test : sig
  val test_expr : SchonfinkelML_frontend.Common.expr -> unit
end
