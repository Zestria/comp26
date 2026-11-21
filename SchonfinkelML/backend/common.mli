[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

type reg =
  | Zero
  | RA
  | SP
  | A0
  | A1
  | A2
  | A3
  | A4
  | A5
  | A6
  | A7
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

type operand =
  | Phys of reg
  | Spill of int

type instr =
  | LB of operand * operand * int
  | LH of operand * operand * int
  | LW of operand * operand * int
  | LD of operand * operand * int
  | LBU of operand * operand * int
  | LHU of operand * operand * int
  | LWU of operand * operand * int
  | SB of operand * operand * int
  | SH of operand * operand * int
  | SW of operand * operand * int
  | SD of operand * operand * int
  | ADDI of operand * operand * int
  | SLTI of operand * operand * int
  | SLTIU of operand * operand * int
  | XORI of operand * operand * int
  | ORI of operand * operand * int
  | ANDI of operand * operand * int
  | SLLI of operand * operand * int
  | SRLI of operand * operand * int
  | SRAI of operand * operand * int
  | ADD of operand * operand * operand
  | SUB of operand * operand * operand
  | SLL of operand * operand * operand
  | SLT of operand * operand * operand
  | SLTU of operand * operand * operand
  | XOR of operand * operand * operand
  | SRL of operand * operand * operand
  | SRA of operand * operand * operand
  | OR of operand * operand * operand
  | AND of operand * operand * operand
  | LUI of operand * int
  | AUIPC of operand * int
  | JAL of operand * string
  | JALR of operand * operand * int
  | BEQ of operand * operand * string
  | BNE of operand * operand * string
  | BLT of operand * operand * string
  | BGE of operand * operand * string
  | BLTU of operand * operand * string
  | BGEU of operand * operand * string
  | MUL of operand * operand * operand
  | MULH of operand * operand * operand
  | MULHSU of operand * operand * operand
  | MULHU of operand * operand * operand
  | DIV of operand * operand * operand
  | DIVU of operand * operand * operand
  | REM of operand * operand * operand
  | REMU of operand * operand * operand
  | ADDIW of operand * operand * int
  | ADDW of operand * operand * operand
  | SUBW of operand * operand * operand
  | SLLW of operand * operand * operand
  | SRLW of operand * operand * operand
  | SRAW of operand * operand * operand
  | ECALL
  | MV of operand * operand
  | J of string
  | LI of operand * int
  | LA of operand * string
  | CALL of string
  | NOP
  | RET

val arg_registers : reg list
val caller_saved : reg list
val callee_saved : reg list

type error =
  | Invalid_immediate of
      { instruction : string
      ; value : int
      ; min : int
      ; max : int
      }
  | Invalid_label of string
  | Unsupported of string
  | Symbol_table_error
  | Invalid_application

val pp_error : Format.formatter -> error -> unit

type 'a checked = ('a, error) result

val ok : 'a -> ('a, 'b) result
val check_range : string -> int -> int -> int -> (int -> 'a) -> ('a, error) result
val imm12 : string -> (int -> 'a) -> int -> ('a, error) result
val imm20 : string -> (int -> 'a) -> int -> ('a, error) result
val shamt64 : string -> (int -> 'a) -> int -> ('a, error) result
val with_label : string -> (string -> 'a) -> ('a, error) result
val lb : operand -> operand -> int -> (instr, error) result
val lh : operand -> operand -> int -> (instr, error) result
val lw : operand -> operand -> int -> (instr, error) result
val ld : operand -> operand -> int -> (instr, error) result
val lbu : operand -> operand -> int -> (instr, error) result
val lhu : operand -> operand -> int -> (instr, error) result
val lwu : operand -> operand -> int -> (instr, error) result
val sb : operand -> operand -> int -> (instr, error) result
val sh : operand -> operand -> int -> (instr, error) result
val sw : operand -> operand -> int -> (instr, error) result
val sd : operand -> operand -> int -> (instr, error) result
val addi : operand -> operand -> int -> (instr, error) result
val slti : operand -> operand -> int -> (instr, error) result
val sltiu : operand -> operand -> int -> (instr, error) result
val xori : operand -> operand -> int -> (instr, error) result
val ori : operand -> operand -> int -> (instr, error) result
val andi : operand -> operand -> int -> (instr, error) result
val slli : operand -> operand -> int -> (instr, error) result
val srli : operand -> operand -> int -> (instr, error) result
val srai : operand -> operand -> int -> (instr, error) result
val add : operand -> operand -> operand -> (instr, 'a) result
val sub : operand -> operand -> operand -> (instr, 'a) result
val sll : operand -> operand -> operand -> (instr, 'a) result
val slt : operand -> operand -> operand -> (instr, 'a) result
val sltu : operand -> operand -> operand -> (instr, 'a) result
val xor : operand -> operand -> operand -> (instr, 'a) result
val srl : operand -> operand -> operand -> (instr, 'a) result
val sra : operand -> operand -> operand -> (instr, 'a) result
val or_ : operand -> operand -> operand -> (instr, 'a) result
val and_ : operand -> operand -> operand -> (instr, 'a) result
val lui : operand -> int -> (instr, error) result
val auipc : operand -> int -> (instr, error) result
val jal : operand -> string -> (instr, error) result
val jalr : operand -> operand -> int -> (instr, error) result
val beq : operand -> operand -> string -> (instr, error) result
val bne : operand -> operand -> string -> (instr, error) result
val blt : operand -> operand -> string -> (instr, error) result
val bge : operand -> operand -> string -> (instr, error) result
val bltu : operand -> operand -> string -> (instr, error) result
val bgeu : operand -> operand -> string -> (instr, error) result
val mul : operand -> operand -> operand -> (instr, 'a) result
val mulh : operand -> operand -> operand -> (instr, 'a) result
val mulhsu : operand -> operand -> operand -> (instr, 'a) result
val mulhu : operand -> operand -> operand -> (instr, 'a) result
val div : operand -> operand -> operand -> (instr, 'a) result
val divu : operand -> operand -> operand -> (instr, 'a) result
val rem : operand -> operand -> operand -> (instr, 'a) result
val remu : operand -> operand -> operand -> (instr, 'a) result
val addiw : operand -> operand -> int -> (instr, error) result
val addw : operand -> operand -> operand -> (instr, 'a) result
val subw : operand -> operand -> operand -> (instr, 'a) result
val sllw : operand -> operand -> operand -> (instr, 'a) result
val srlw : operand -> operand -> operand -> (instr, 'a) result
val sraw : operand -> operand -> operand -> (instr, 'a) result
val ecall : (instr, 'a) result
val call : string -> (instr, 'a) result
val mv : operand -> operand -> (instr, 'a) result
val j : string -> (instr, 'a) result
val li : operand -> int -> (instr, 'a) result
val la : operand -> string -> (instr, error) result
val nop : (instr, 'a) result
val ret : (instr, 'a) result
