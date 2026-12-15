[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Принтер для типизированного AST ассемблера. *)

open Asm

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

let print_instr = function
  | Li (rd, imm) -> "li " ^ reg_name rd ^ ", " ^ Int64.to_string imm
  | La (rd, sym) -> "la " ^ reg_name rd ^ ", " ^ sym
  | Mv (rd, rs) -> "mv " ^ reg_name rd ^ ", " ^ reg_name rs
  | Addi (rd, rs, imm) ->
    "addi " ^ reg_name rd ^ ", " ^ reg_name rs ^ ", " ^ string_of_int imm
  | Add (rd, rs1, rs2) -> "add " ^ reg_name rd ^ ", " ^ reg_name rs1 ^ ", " ^ reg_name rs2
  | Sub (rd, rs1, rs2) -> "sub " ^ reg_name rd ^ ", " ^ reg_name rs1 ^ ", " ^ reg_name rs2
  | Mul (rd, rs1, rs2) -> "mul " ^ reg_name rd ^ ", " ^ reg_name rs1 ^ ", " ^ reg_name rs2
  | Slt (rd, rs1, rs2) -> "slt " ^ reg_name rd ^ ", " ^ reg_name rs1 ^ ", " ^ reg_name rs2
  | Ld (rd, { base; off }) ->
    "ld " ^ reg_name rd ^ ", " ^ string_of_int off ^ "(" ^ reg_name base ^ ")"
  | Sd (rs, { base; off }) ->
    "sd " ^ reg_name rs ^ ", " ^ string_of_int off ^ "(" ^ reg_name base ^ ")"
  | Sb (rs, { base; off }) ->
    "sb " ^ reg_name rs ^ ", " ^ string_of_int off ^ "(" ^ reg_name base ^ ")"
  | Beq (rs1, rs2, label) -> "beq " ^ reg_name rs1 ^ ", " ^ reg_name rs2 ^ ", " ^ label
  | Blt (rs1, rs2, label) -> "blt " ^ reg_name rs1 ^ ", " ^ reg_name rs2 ^ ", " ^ label
  | Bge (rs1, rs2, label) -> "bge " ^ reg_name rs1 ^ ", " ^ reg_name rs2 ^ ", " ^ label
  | Beqz (rs, label) -> "beqz " ^ reg_name rs ^ ", " ^ label
  | Bnez (rs, label) -> "bnez " ^ reg_name rs ^ ", " ^ label
  | Bltz (rs, label) -> "bltz " ^ reg_name rs ^ ", " ^ label
  | Bgez (rs, label) -> "bgez " ^ reg_name rs ^ ", " ^ label
  | Bgtz (rs, label) -> "bgtz " ^ reg_name rs ^ ", " ^ label
  | Blez (rs, label) -> "blez " ^ reg_name rs ^ ", " ^ label
  | J label -> "j " ^ label
  | Call label -> "call " ^ label
  | Ret -> "ret"
;;

let print_items items =
  let buf = Buffer.create 4096 in
  let print_directive = function
    | Text -> Buffer.add_string buf "  .text\n"
    | Globl name -> Buffer.add_string buf ("  .globl " ^ name ^ "\n")
  in
  let rec print_items_loop = function
    | [] -> ()
    | Instr instr :: rest ->
      let instr_str = print_instr instr in
      Buffer.add_string buf ("  " ^ instr_str ^ "\n");
      print_items_loop rest
    | Label name :: rest ->
      Buffer.add_string buf (name ^ ":\n");
      print_items_loop rest
    | Directive d :: rest ->
      (match d with
       | Globl _ when Buffer.length buf > 0 -> Buffer.add_string buf "\n"
       | _ -> ());
      print_directive d;
      print_items_loop rest
  in
  print_items_loop items;
  Buffer.contents buf
;;
