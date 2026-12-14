[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Типизированный AST ассемблера RISC-V 64. *)

type reg =
  | Zero
  | Ra
  | Sp
  | Gp
  | Tp
  | T0
  | T1
  | T2
  | T3
  | T4
  | T5
  | T6
  | S0
  | S1
  | S2
  | S3
  | S4
  | S5
  | S6
  | S7
  | S8
  | S9
  | S10
  | S11
  | A0
  | A1
  | A2
  | A3
  | A4
  | A5
  | A6
  | A7

let reg_name = function
  | Zero -> "zero"
  | Ra -> "ra"
  | Sp -> "sp"
  | Gp -> "gp"
  | Tp -> "tp"
  | T0 -> "t0"
  | T1 -> "t1"
  | T2 -> "t2"
  | T3 -> "t3"
  | T4 -> "t4"
  | T5 -> "t5"
  | T6 -> "t6"
  | S0 -> "s0"
  | S1 -> "s1"
  | S2 -> "s2"
  | S3 -> "s3"
  | S4 -> "s4"
  | S5 -> "s5"
  | S6 -> "s6"
  | S7 -> "s7"
  | S8 -> "s8"
  | S9 -> "s9"
  | S10 -> "s10"
  | S11 -> "s11"
  | A0 -> "a0"
  | A1 -> "a1"
  | A2 -> "a2"
  | A3 -> "a3"
  | A4 -> "a4"
  | A5 -> "a5"
  | A6 -> "a6"
  | A7 -> "a7"
;;

let fits12 x = x >= -2048 && x <= 2047

type addr =
  { base : reg
  ; off : int
  }

type directive =
  | Text
  | Globl of string

type instr =
  | Li of reg * int64
  | La of reg * string
  | Mv of reg * reg
  | Addi of reg * reg * int
  | Add of reg * reg * reg
  | Sub of reg * reg * reg
  | Mul of reg * reg * reg
  | Slt of reg * reg * reg
  | Ld of reg * addr
  | Sd of reg * addr
  | Sb of reg * addr
  | Beq of reg * reg * string
  | Blt of reg * reg * string
  | Bge of reg * reg * string
  | Beqz of reg * string
  | Bnez of reg * string
  | Bltz of reg * string
  | Bgez of reg * string
  | Bgtz of reg * string
  | Blez of reg * string
  | J of string
  | Call of string
  | Ret

type item =
  | Instr of instr
  | Label of string
  | Directive of directive
