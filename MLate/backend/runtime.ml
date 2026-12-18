[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Текстовый рантайм: готовый ассемблер, вставляется в начало вывода. *)

let text =
  {|
  .text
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

  .balign 4
ml_apply:
  mv t0, a0
  mv t4, a1
  ld t6, 0(t0)
  ld t1, 8(t0)
  beqz t1, .Lap0
  li t5, 1
  beq t1, t5, .Lap1
  li t5, 2
  beq t1, t5, .Lap2
  li t5, 3
  beq t1, t5, .Lap3
  li t5, 4
  beq t1, t5, .Lap4
  li t5, 5
  beq t1, t5, .Lap5
  li t5, 6
  beq t1, t5, .Lap6
  li t5, 7
  beq t1, t5, .Lap7
  li a0, 2
  li a7, 94
  ecall

.Lap0:
  mv a0, t4
  jr t6

.Lap1:
  ld a0, 16(t0)
  mv a1, t4
  jr t6

.Lap2:
  ld a0, 16(t0)
  ld a1, 24(t0)
  mv a2, t4
  jr t6

.Lap3:
  ld a0, 16(t0)
  ld a1, 24(t0)
  ld a2, 32(t0)
  mv a3, t4
  jr t6

.Lap4:
  ld a0, 16(t0)
  ld a1, 24(t0)
  ld a2, 32(t0)
  ld a3, 40(t0)
  mv a4, t4
  jr t6

.Lap5:
  ld a0, 16(t0)
  ld a1, 24(t0)
  ld a2, 32(t0)
  ld a3, 40(t0)
  ld a4, 48(t0)
  mv a5, t4
  jr t6

.Lap6:
  ld a0, 16(t0)
  ld a1, 24(t0)
  ld a2, 32(t0)
  ld a3, 40(t0)
  ld a4, 48(t0)
  ld a5, 56(t0)
  mv a6, t4
  jr t6

.Lap7:
  ld a0, 16(t0)
  ld a1, 24(t0)
  ld a2, 32(t0)
  ld a3, 40(t0)
  ld a4, 48(t0)
  ld a5, 56(t0)
  ld a6, 64(t0)
  mv a7, t4
  jr t6

  .globl _start
  .balign 4
_start:
  .option push
  .option norelax
  la gp, __global_pointer$
  .option pop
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
  call f_main
  li a0, 0
  li a7, 94
  ecall

  .data
  .balign 16
closure_print_int:
  .quad print_int, 0
|}
;;
