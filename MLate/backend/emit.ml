[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "*/"]

(** Эмиттер ассемблерного кода RISC-V 64.
    Накопитель Asm.item в обратном порядке, счётчик меток. *)

open Asm

type t =
  { mutable items : item list
  ; mutable label_counter : int
  }
[@@zanuda "-mutability_check"]
(* накопитель линейный, наружу не торчит, пересоздаётся на компиляцию *)

let create () = { items = []; label_counter = 0 }

let emit_instr t instr = t.items <- Instr instr :: t.items
[@@zanuda "-mutability_check"]
;;


let emit_label t name = t.items <- Label name :: t.items [@@zanuda "-mutability_check"]

let emit_directive t dir = t.items <- Directive dir :: t.items
[@@zanuda "-mutability_check"]
;;

let flush t =
  let items = List.rev t.items in
  t.items <- [];
  items
[@@zanuda "-mutability_check"]
;;


let fresh_label t =
  let n = t.label_counter in
  t.label_counter <- n + 1;
  Printf.sprintf ".L%d" n
[@@zanuda "-mutability_check"]
;;

(* T4/T5/T6 зарезервированы под скретч эмиттера; кодоген их не использует. *)
let scratch r1 r2 =
  if r1 <> T5 && r2 <> T5 then T5
  else if r1 <> T6 && r2 <> T6 then T6
  else T4

module Reg = struct
  let zero = Zero
  let ra = Ra
  let sp = Sp
  let gp = Gp
  let tp = Tp
  let t0 = T0
  let t1 = T1
  let t2 = T2
  let t3 = T3
  let t4 = T4
  let t5 = T5
  let t6 = T6
  let s0 = S0
  let s1 = S1
  let s2 = S2
  let s3 = S3
  let s4 = S4
  let s5 = S5
  let s6 = S6
  let s7 = S7
  let s8 = S8
  let s9 = S9
  let s10 = S10
  let s11 = S11
  let a0 = A0
  let a1 = A1
  let a2 = A2
  let a3 = A3
  let a4 = A4
  let a5 = A5
  let a6 = A6
  let a7 = A7
  let arg_regs = [ A0; A1; A2; A3; A4; A5; A6; A7 ]
end

let li64 t rd (imm : int64) = emit_instr t (Li (rd, imm))

let addi t rd rs1 imm =
  if fits12 imm
  then emit_instr t (Addi (rd, rs1, imm))
  else (
    let s = scratch rs1 rs1 in
    li64 t s (Int64.of_int imm);
    emit_instr t (Add (rd, rs1, s)))
;;

let add t rd rs1 rs2 = emit_instr t (Add (rd, rs1, rs2))
let sub t rd rs1 rs2 = emit_instr t (Sub (rd, rs1, rs2))

let ld t rd rs1 offset =
  if fits12 offset
  then emit_instr t (Ld (rd, { base = rs1; off = offset }))
  else (
    let s = scratch rs1 rs1 in
    li64 t s (Int64.of_int offset);
    emit_instr t (Add (s, rs1, s));
    emit_instr t (Ld (rd, { base = s; off = 0 })))
;;

(* T4/T5/T6 зарезервированы под скретч эмиттера; кодоген их не использует. *)
let sd t rs2 rs1 offset =
  if fits12 offset
  then emit_instr t (Sd (rs2, { base = rs1; off = offset }))
  else (
    let s = scratch rs1 rs2 in
    li64 t s (Int64.of_int offset);
    emit_instr t (Add (s, rs1, s));
    emit_instr t (Sd (rs2, { base = s; off = 0 })))
;;

let sb t rs2 rs1 offset =
  if fits12 offset
  then emit_instr t (Sb (rs2, { base = rs1; off = offset }))
  else (
    let s = scratch rs1 rs2 in
    li64 t s (Int64.of_int offset);
    emit_instr t (Add (s, rs1, s));
    emit_instr t (Sb (rs2, { base = s; off = 0 })))
;;

let mv t rd rs = emit_instr t (Mv (rd, rs))
let j t label = emit_instr t (J label)
let call t label = emit_instr t (Call label)
let ret t = emit_instr t Ret
let beqz t rs label = emit_instr t (Beqz (rs, label))
let bnez t rs label = emit_instr t (Bnez (rs, label))
let bltz t rs label = emit_instr t (Bltz (rs, label))
let bgez t rs label = emit_instr t (Bgez (rs, label))
let bgtz t rs label = emit_instr t (Bgtz (rs, label))
let blez t rs label = emit_instr t (Blez (rs, label))
let beq t rs1 rs2 label = emit_instr t (Beq (rs1, rs2, label))
let blt t rs1 rs2 label = emit_instr t (Blt (rs1, rs2, label))
let bge t rs1 rs2 label = emit_instr t (Bge (rs1, rs2, label))
let mul t rd rs1 rs2 = emit_instr t (Mul (rd, rs1, rs2))
let slt t rd rs1 rs2 = emit_instr t (Slt (rd, rs1, rs2))
let la t rd sym = emit_instr t (La (rd, sym))
