[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Tests for the recursive use validation pass. The helpers below are exported
    to keep the module free of unused values. *)

open SchonfinkelML_frontend.Common

(** [accepts e] is [true] when [e] passes the recursive-use validation. *)
val accepts : expr -> bool

(** [rejects e] is [true] when [e] fails the recursive-use validation. *)
val rejects : expr -> bool
