[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Текстовый рантайм: готовый ассемблер, вставляется в начало вывода. *)

let oom =
  {|
  .balign 4
ml_oom:
  li a0, 2
  la a1, ml_oom_msg
  la a2, ml_oom_msg_end
  sub a2, a2, a1
  li a7, 64
  ecall
  li a0, 1
  li a7, 94
  ecall
ml_oom_msg:
  .ascii "not enough memory on heap\n"
ml_oom_msg_end:
|}
;;

let print_int =
  {|
  .balign 4
print_int:
  addi sp, sp, -32
  addi t1, sp, 32
  mv t0, a0
  li t3, 0
  bgez a0, .Lpi_digits
  li t3, 1
  neg t0, a0
.Lpi_digits:
  li t2, 10
.Lpi_loop:
  remu t4, t0, t2
  addi t4, t4, 48
  addi t1, t1, -1
  sb t4, 0(t1)
  divu t0, t0, t2
  bnez t0, .Lpi_loop
  beqz t3, .Lpi_write
  li t4, 45
  addi t1, t1, -1
  sb t4, 0(t1)
.Lpi_write:
  mv a1, t1
  addi a2, sp, 32
  sub a2, a2, t1
  li a0, 1
  li a7, 64
  ecall
  li a0, 0
  addi sp, sp, 32
  ret
|}
;;

let apply =
  {|
  .balign 4
ml_apply:
  mv t0, a0
  mv a0, a1
  addi a1, t0, 8
  ld t0, 0(t0)
  jr t0
|}
;;

let heap_init =
  {|
  li a0, 0
  li a1, 1073741824
  li a2, 3
  li a3, 0x4022
  li a4, -1
  li a5, 0
  li a7, 222
  ecall
  bltz a0, ml_oom
  mv s10, a0
  li t0, 1073741824
  add s11, s10, t0
|}
;;

let closure_print_int =
  {|
  .data
  .balign 16
closure_print_int:
  .quad print_int
|}
;;

let text items =
  let open Asm in
  let uses label =
    List.exists
      (function
        | Instr (Call name | La (_, name) | Blt (_, _, name)) -> name = label
        | _ -> false)
      items
  in
  let heap = uses "ml_oom" in
  let closure = uses "closure_print_int" in
  Printf.sprintf
    {|  .text
%s%s%s
  .globl _start
  .balign 4
_start:
  .option push
  .option norelax
  la gp, __global_pointer$
  .option pop
%s  call f_main
  li a0, 0
  li a7, 94
  ecall
%s|}
    (if heap then oom else "")
    (if closure || uses "print_int" then print_int else "")
    (if uses "ml_apply" then apply else "")
    (if heap then heap_init else "")
    (if closure then closure_print_int else "")
;;
