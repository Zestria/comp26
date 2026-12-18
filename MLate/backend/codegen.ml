[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** Единый модуль кодогенерации RISC-V 64 (lp64d) без вспомогательных модулей. *)

module Lifted_ast = MLate_middleend.Lifted_ast
module Ast = MLate_frontend.Ast
open Lifted_ast
open Asm
open Emit
open Emit.StateResult
open Runtime

(* ---------- Helpers ---------- *)

let align16 x = (x + 15) / 16 * 16

let sanitize = function
  | ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_') as c -> c
  | _ -> '_'
;;

let function_name name = "f_" ^ String.map sanitize name
let global_name name = "g_" ^ String.map sanitize name

(* ---------- Types ---------- *)

type resolved =
  | RLocal of int
  | RGlobal of string
  | RBuiltin

type frame_info =
  { param_slots : (string * int) list
  ; slots_needed : int
  ; needs_ra : bool
  ; frame_size : int
  }

(* ---------- Arity table ---------- *)

let build_arities program =
  let rec build acc = function
    | [] -> Ok acc
    | { label; parameters } :: rest ->
      let arity = List.length parameters in
      if List.mem_assoc label acc
      then Error (Printf.sprintf "duplicate function label: %s" label)
      else if arity < 1
      then Error (Printf.sprintf "unsupported arity %d for %s" arity label)
      else build ((label, arity) :: acc) rest
  in
  build [] program.functions
;;

let find_arity table label =
  match List.assoc_opt label table with
  | Some a -> Ok a
  | None when label = "print_int" -> Ok 1
  | None -> Error ("unknown label: " ^ label)
;;

(* ---------- Checks ---------- *)

let check_bindings program =
  let rec check seen = function
    | [] -> Ok ()
    | { name } :: _ when List.mem name seen ->
      Error (Printf.sprintf "duplicate binding name: %s" name)
    | { name } :: rest -> check (name :: seen) rest
  in
  check [] program.bindings
;;

(* ---------- Frame ---------- *)

let rec count_alet_aexpr = function
  | ACExpr c -> count_alet_cexpr c
  | ALet (_, rhs, body) ->
      max (count_alet_cexpr rhs) (1 + count_alet_aexpr body)

and count_alet_cexpr = function
  | CImm _ -> 0
  | CBinop _ -> 0
  | CIf (_, t, e) -> max (count_alet_aexpr t) (count_alet_aexpr e)
  | CPartialApply _ -> 0
  | CCall (_, args) -> max 0 (List.length args - 1) (* outgoing captures *)
  | CApply _ -> 0
;;

let count_alet body = count_alet_aexpr body

let rec has_call_c = function
  | CImm _ | CBinop _ | CPartialApply _ -> false
  | CCall _ -> true
  | CApply _ -> true
  | CIf (_, t, e) -> has_call_aexpr t || has_call_aexpr e

and has_call_aexpr = function
  | ACExpr c -> has_call_c c
  | ALet (_, rhs, body) -> has_call_c rhs || has_call_aexpr body
;;

let has_call body = has_call_aexpr body

let analyze decl =
  let num_params = List.length decl.parameters in
  let slots = num_params + count_alet decl.body in
  let needs_ra = has_call decl.body in
  let frame_size = align16 ((8 * slots) + if needs_ra then 8 else 0) in
  { param_slots = List.mapi (fun i n -> n, i) decl.parameters
  ; slots_needed = slots
  ; needs_ra
  ; frame_size
  }
;;

(* ---------- Name resolution ---------- *)

let resolve env globals name =
  match List.assoc_opt name env with
  | Some slot -> Ok (RLocal slot)
  | None ->
    if List.mem name globals
    then Ok (RGlobal name)
    else if name = "print_int"
    then Ok RBuiltin
    else Error (Printf.sprintf "unbound variable: %s" name)
;;

(* ---------- Codegen ---------- *)

let rec gen_immexpr globals env imm rd =
  match imm with
  | IInt n ->
    let* () = li64 rd (Int64.of_int n) in
    return ()
  | IVar name ->
    (match resolve env globals name with
     | Ok (RLocal slot) ->
        let* () = ld rd Reg.sp (slot * 8) in
        return ()
     | Ok (RGlobal name) ->
        let* () = la rd (global_name name) in
        let* () = ld rd rd 0 in
        return ()
     | Ok RBuiltin ->
        let* () = la rd "closure_print_int" in
        return ()
     | Error e -> fail e)
;;

let rec gen_cbinop globals env op left right =
  let* () = gen_immexpr globals env left Reg.t0 in
  match op with
  | Ast.Plus ->
    (match right with
     | IInt n when fits12 n ->
        let* () = addi Reg.a0 Reg.t0 n in
        return ()
     | _ ->
        let* () = gen_immexpr globals env right Reg.t1 in
        let* () = add Reg.a0 Reg.t0 Reg.t1 in
        return ())
  | Ast.Minus ->
    (match right with
     | IInt n when fits12 (-n) ->
        let* () = addi Reg.a0 Reg.t0 (-n) in
        return ()
     | _ ->
        let* () = gen_immexpr globals env right Reg.t1 in
        let* () = sub Reg.a0 Reg.t0 Reg.t1 in
        return ())
  | Ast.Times ->
    let* () = gen_immexpr globals env right Reg.t1 in
    let* () = mul Reg.a0 Reg.t0 Reg.t1 in
    return ()
  | Ast.Lt ->
    let* () = gen_immexpr globals env right Reg.t1 in
    let* () = slt Reg.a0 Reg.t0 Reg.t1 in
    return ()
;;

(* gen_aexpr, gen_fcexpr are mutually recursive *)
let rec gen_aexpr table globals env aexpr d =
  match aexpr with
  | ACExpr cexpr -> gen_fcexpr table globals env cexpr d
  | ALet (name, rhs, body) ->
      let* () = gen_fcexpr table globals env rhs d in
      let* () = sd Reg.a0 Reg.sp (d * 8) in
      gen_aexpr table globals ((name, d) :: env) body (d + 1)

and gen_fcexpr table globals env cexpr d =
  match cexpr with
  | CImm imm -> gen_immexpr globals env imm Reg.a0
  | CBinop (op, left, right) -> gen_cbinop globals env op left right
  | CIf (c, t, e_expr) -> gen_cif table globals env c t e_expr d
  | CPartialApply (label, args) -> gen_cpartial table globals env label args
  | CCall (label, args) -> gen_ccall table globals env label args d
  | CApply (f, x) -> gen_capply table globals env f x
and gen_ccall table globals env label args d =
  (match find_arity table label with
   | Error m -> fail m
   | Ok arity ->
      if List.length args <> arity
      then fail (Printf.sprintf "CCall %s: expected %d args, got %d" label arity (List.length args))
      else
        (* The last argument goes in a0. Earlier arguments form the environment
           in the caller's free frame slots, starting at slot d. *)
        let rec load_args i = function
          | [] -> fail "missing argument"
          | [ arg ] -> gen_immexpr globals env arg Reg.a0
          | arg :: rest ->
            let* () = gen_immexpr globals env arg Reg.t0 in
            let* () = sd Reg.t0 Reg.a1 (8 * i) in
            load_args (i + 1) rest
        in
        let* () = if arity > 1 then addi Reg.a1 Reg.sp (8 * d) else return () in
        let* () = load_args 0 args in
        call (if List.mem_assoc label table then function_name label else "print_int"))

and gen_cif table globals env c t_expr e_expr d =
  let* label_else = fresh_label in
  let* label_end = fresh_label in
  let* () = gen_immexpr globals env c Reg.t0 in
  let* () = beqz Reg.t0 label_else in
  let* () = gen_aexpr table globals env t_expr d in
  let* () = j label_end in
  let* () = emit_label label_else in
  let* () = gen_aexpr table globals env e_expr d in
  let* () = emit_label label_end in
  return ()

and gen_capply table globals env f x =
  match f with
  | IVar name ->
    (match resolve env globals name with
     | Error m -> fail m
     | Ok RBuiltin ->
        let* () = gen_immexpr globals env x Reg.a0 in
        let* () = call "print_int" in
        return ()
     | Ok (RLocal slot) ->
        let* () = ld Reg.a0 Reg.sp (slot * 8) in
        let* () = gen_immexpr globals env x Reg.a1 in
        let* () = call "ml_apply" in
        return ()
     | Ok (RGlobal name) ->
        let* () = la Reg.a0 (global_name name) in
        let* () = ld Reg.a0 Reg.a0 0 in
        let* () = gen_immexpr globals env x Reg.a1 in
        let* () = call "ml_apply" in
        return ())
  | _ ->
    let* () = gen_immexpr globals env f Reg.a0 in
    let* () = gen_immexpr globals env x Reg.a1 in
    let* () = call "ml_apply" in
    return ()

and gen_cpartial table globals env label args =
  (match find_arity table label with
   | Error m -> fail m
   | Ok arity ->
      let k = arity - 1 in
      if List.length args <> k
      then fail (Printf.sprintf "CPartialApply %s: expected %d args, got %d" label k (List.length args))
      else if label = "print_int" && not (List.mem_assoc label table)
      then (
        (* builtin print_int: use closure_print_int, no allocation *)
        let* () = la Reg.a0 "closure_print_int" in
        return ())
      else (
        let size = align16 (8 + (8 * k)) in
        let* () = mv Reg.a0 Reg.s10 in
        let* () = addi Reg.t3 Reg.s10 size in
        let* () = blt Reg.s11 Reg.t3 "ml_oom" in
        let* () = mv Reg.s10 Reg.t3 in
        let code_sym = function_name label in
        let* () = la Reg.t0 code_sym in
        let* () = sd Reg.t0 Reg.a0 0 in
        let rec store_captures i = function
          | [] -> return ()
          | arg :: rest ->
            let* () = gen_immexpr globals env arg Reg.t0 in
            let* () = sd Reg.t0 Reg.a0 (8 + (8 * i)) in
            store_captures (i + 1) rest
        in
        store_captures 0 args))
;;

let gen_function table globals (decl : code_decl) : unit StateResult.t =
  let frame = analyze decl in
  let mangled = function_name decl.label in
  let* () = emit_directive (Globl mangled) in
  let* () = emit_label mangled in
  (* Prologue *)
  let* () =
    if frame.frame_size > 0
    then
      if fits12 (-frame.frame_size)
      then addi Reg.sp Reg.sp (-frame.frame_size)
      else (
        let* () = li64 Reg.t6 (Int64.of_int frame.frame_size) in
        sub Reg.sp Reg.sp Reg.t6)
    else return ()
  in
  let* () =
    if frame.needs_ra
    then sd Reg.ra Reg.sp (frame.slots_needed * 8)
    else return ()
  in
  (* Store parameters *)
  let rec store_params = function
    | [] -> return ()
    | [ _, slot ] -> sd Reg.a0 Reg.sp (slot * 8)
    | (_, slot) :: rest ->
      let* () = ld Reg.t0 Reg.a1 (slot * 8) in
      let* () = sd Reg.t0 Reg.sp (slot * 8) in
      store_params rest
  in
  let* () = store_params frame.param_slots in
  let env = frame.param_slots in
  let num_params = List.length decl.parameters in
  let* () = gen_aexpr table globals env decl.body num_params in
  (* Epilogue *)
  let* () =
    if frame.needs_ra
    then ld Reg.ra Reg.sp (frame.slots_needed * 8)
    else return ()
  in
  let* () =
    if frame.frame_size > 0
    then
      if fits12 frame.frame_size
      then addi Reg.sp Reg.sp frame.frame_size
      else (
        let* () = li64 Reg.t6 (Int64.of_int frame.frame_size) in
        add Reg.sp Reg.sp Reg.t6)
    else return ()
  in
  let* () = ret in
  return ();;

let gen_f_main table globals bindings : unit StateResult.t =
  let max_slots = List.fold_left (fun acc b -> max acc (count_alet b.body)) 0 bindings in
  let needs_ra = List.exists (fun b -> has_call b.body) bindings in
  let frame_size = align16 ((8 * max_slots) + if needs_ra then 8 else 0) in
  let mangled = "f_main" in
  let* () = emit_directive (Globl mangled) in
  let* () = emit_label mangled in
  (* Prologue *)
  let* () =
    if frame_size > 0
    then
      if fits12 (-frame_size)
      then addi Reg.sp Reg.sp (-frame_size)
      else (
        let* () = li64 Reg.t6 (Int64.of_int frame_size) in
        sub Reg.sp Reg.sp Reg.t6)
    else return ()
  in
  let* () = if needs_ra then sd Reg.ra Reg.sp (max_slots * 8) else return () in
  (* Generate each binding *)
  let rec gen_all = function
    | [] -> return ()
    | { name; body } :: rest ->
      let* () = gen_aexpr table globals [] body 0 in
      let* () = la Reg.t2 (global_name name) in
      let* () = sd Reg.a0 Reg.t2 0 in
      gen_all rest
  in
  let* () = gen_all bindings in
  (* Epilogue *)
  let* () = if needs_ra then ld Reg.ra Reg.sp (max_slots * 8) else return () in
  let* () =
    if frame_size > 0
    then
      if fits12 frame_size
      then addi Reg.sp Reg.sp frame_size
      else (
        let* () = li64 Reg.t6 (Int64.of_int frame_size) in
        add Reg.sp Reg.sp Reg.t6)
    else return ()
  in
  let* () = ret in
  return ();;

(* ---------- Main entry ---------- *)

let generate program =
  match build_arities program with
  | Error e -> Error e
  | Ok table ->
    let globals = List.map (fun b -> b.name) program.bindings in
    match check_bindings program with
    | Error e -> Error e
    | Ok () ->
      let computation =
        let* () = emit_directive Text in
        let* () = iter_m (gen_function table globals) program.functions in
        let* () = gen_f_main table globals program.bindings in
        (* Emit .bss for globals *)
        let* items = flush in
        let asm = Asm_printer.print_items items in
        let bss =
          match globals with
          | [] -> ""
          | _ ->
            Printf.sprintf
              "\n.bss\n.balign 8\n%s"
              (String.concat
                 "\n"
                 (List.map (fun name -> global_name name ^ ": .skip 8") globals))
        in
        return (Runtime.text items ^ "\n" ^ asm ^ bss ^ "\n")
      in
      match Emit.StateResult.run Emit.initial_state computation with
      | Ok (out, _) -> Ok out
      | Error e -> Error e
;;
