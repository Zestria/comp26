[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Эмиттер ассемблерного кода RISC-V 64.
    Накопитель Asm.item в обратном порядке, счётчик меток. *)

open Asm

type state = { items : item list; label_counter : int }

module StateResult = struct
  type 'a t = state -> ('a * state, string) result
  let return v s = Ok (v, s)
  let fail msg _s = Error msg
  let ( let* ) m f s =
    match m s with Ok (v, s) -> f v s | Error e -> Error e
  let get s = Ok (s, s)
  let put s _ = Ok ((), s)
  let modify f s = Ok ((), f s)
  let rec iter_m f = function
    | [] -> return ()
    | x :: xs -> let* () = f x in iter_m f xs
  let run s0 m = m s0
end

open StateResult

let initial_state = { items = []; label_counter = 0 }

let emit_instr instr =
  modify (fun s -> { s with items = Instr instr :: s.items })

let emit_label name =
  modify (fun s -> { s with items = Label name :: s.items })

let emit_directive dir =
  modify (fun s -> { s with items = Directive dir :: s.items })

let flush =
  let* s = get in
  let* () = put { s with items = [] } in
  return (List.rev s.items)

let fresh_label =
  let* s = get in
  let* () = put { s with label_counter = s.label_counter + 1 } in
  return (Printf.sprintf ".L%d" s.label_counter)

(* T4/T5/T6 зарезервированы под скретч эмиттера; кодоген их не использует. *)
let scratch r1 r2 =
  if r1 <> T5 && r2 <> T5 then T5
  else if r1 <> T6 && r2 <> T6 then T6
  else T4

module Reg = struct
  let ra = Ra
  let sp = Sp
  let t0 = T0
  let t1 = T1
  let t2 = T2
  let t3 = T3
  let t6 = T6
  let s10 = S10
  let s11 = S11
  let a0 = A0
  let a1 = A1
end

let li64 rd (imm : int64) = emit_instr (Li (rd, imm))

let addi rd rs1 imm =
  if fits12 imm
  then emit_instr (Addi (rd, rs1, imm))
  else (
    let s = scratch rs1 rs1 in
    let* () = li64 s (Int64.of_int imm) in
    let* () = emit_instr (Add (rd, rs1, s)) in
    return ())

let add rd rs1 rs2 = emit_instr (Add (rd, rs1, rs2))
let sub rd rs1 rs2 = emit_instr (Sub (rd, rs1, rs2))

let ld rd rs1 offset =
  if fits12 offset
  then emit_instr (Ld (rd, { base = rs1; off = offset }))
  else (
    let s = scratch rs1 rs1 in
    let* () = li64 s (Int64.of_int offset) in
    let* () = emit_instr (Add (s, rs1, s)) in
    let* () = emit_instr (Ld (rd, { base = s; off = 0 })) in
    return ())

(* T4/T5/T6 зарезервированы под скретч эмиттера; кодоген их не использует. *)
let sd rs2 rs1 offset =
  if fits12 offset
  then emit_instr (Sd (rs2, { base = rs1; off = offset }))
  else (
    let s = scratch rs1 rs2 in
    let* () = li64 s (Int64.of_int offset) in
    let* () = emit_instr (Add (s, rs1, s)) in
    let* () = emit_instr (Sd (rs2, { base = s; off = 0 })) in
    return ())

let mv rd rs = emit_instr (Mv (rd, rs))
let j label = emit_instr (J label)
let call label = emit_instr (Call label)
let ret = emit_instr Ret
let beqz rs label = emit_instr (Beqz (rs, label))
let blt rs1 rs2 label = emit_instr (Blt (rs1, rs2, label))
let mul rd rs1 rs2 = emit_instr (Mul (rd, rs1, rs2))
let slt rd rs1 rs2 = emit_instr (Slt (rd, rs1, rs2))
let la rd sym = emit_instr (La (rd, sym))
