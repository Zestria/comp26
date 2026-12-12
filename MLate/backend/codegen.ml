[@@@ocaml.text "/*"]

(** Copyright 2021-2026, vyacheslavtech, jiroldini, f2busterenko and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "*/"]

(** Единый модуль кодогенерации RISC-V 64 (lp64d) без вспомогательных модулей. *)

module Lifted_ast = MLate_middleend.Lifted_ast
module Ast = MLate_frontend.Ast
open Lifted_ast
open Asm
open Emit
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
      else if arity < 1 || arity > 8
      then Error (Printf.sprintf "unsupported arity %d for %s" arity label)
      else Result.bind (build acc rest) (fun acc -> Ok ((label, arity) :: acc))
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
    | { name } :: rest ->
      if List.mem name seen
      then Error (Printf.sprintf "duplicate binding name: %s" name)
      else check (name :: seen) rest
  in
  check [] program.bindings
;;

let rec check_cexpr table = function
  | CImm _ -> Ok ()
  | CBinop (_, l, r) ->
    Result.bind (check_immexpr table l) (fun () -> check_immexpr table r)
  | CIf (c, t, e) ->
    Result.bind (check_immexpr table c) (fun () ->
      Result.bind (check_aexpr table t) (fun () -> check_aexpr table e))
  | CPartialApply (label, args) ->
    Result.bind (find_arity table label) (fun arity ->
      if List.length args <> arity - 1
      then
        Error
          (Printf.sprintf
             "CPartialApply %s: expected %d args, got %d"
             label
             (arity - 1)
             (List.length args))
      else Ok ())
  | CCall (label, args) ->
    Result.bind (find_arity table label) (fun arity ->
      if List.length args <> arity
      then
        Error
          (Printf.sprintf
             "CCall %s: expected %d args, got %d"
             label
             arity
             (List.length args))
      else Ok ())
  | CApply (f, x) -> Result.bind (check_immexpr table f) (fun () -> check_immexpr table x)

and check_immexpr _ = function
  | IInt _ -> Ok ()
  | IVar _ -> Ok ()

and check_aexpr table = function
  | ACExpr c -> check_cexpr table c
  | ALet (_, rhs, body) ->
    Result.bind (check_cexpr table rhs) (fun () -> check_aexpr table body)
;;

let check_program program table =
  Result.bind (check_bindings program) (fun () ->
    let rec check_all_funcs (funcs : code_decl list) : (unit, string) Result.t =
      match funcs with
      | [] -> Ok ()
      | d :: rest -> Result.bind (check_aexpr table d.body) (fun () -> check_all_funcs rest)
    in
    let rec check_all_bindings (bindings : binding list) : (unit, string) Result.t =
      match bindings with
      | [] -> Ok ()
      | b :: rest -> Result.bind (check_aexpr table b.body) (fun () -> check_all_bindings rest)
    in
    Result.bind (check_all_funcs program.functions) (fun () ->
      check_all_bindings program.bindings))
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
  | CCall _ -> 0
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

let rec gen_immexpr e globals env imm rd =
  match imm with
  | IInt n ->
    Emit.li64 e rd (Int64.of_int n);
    Ok ()
  | IVar name ->
    (match resolve env globals name with
     | Ok (RLocal slot) ->
       Emit.ld e rd Emit.Reg.sp (slot * 8);
       Ok ()
     | Ok (RGlobal name) ->
       Emit.la e rd (global_name name);
       Emit.ld e rd rd 0;
       Ok ()
     | Ok RBuiltin ->
       Emit.la e rd "closure_print_int";
       Ok ()
     | Error e -> Error e)
;;

let rec gen_cbinop e globals env op left right =
  Result.bind (gen_immexpr e globals env left Emit.Reg.t0) (fun () ->
    match op with
    | Ast.Plus ->
      (match right with
       | IInt n when fits12 n ->
         Emit.addi e Emit.Reg.a0 Emit.Reg.t0 n;
         Ok ()
       | _ ->
         Result.bind (gen_immexpr e globals env right Emit.Reg.t1) (fun () ->
           Emit.add e Emit.Reg.a0 Emit.Reg.t0 Emit.Reg.t1;
           Ok ()))
    | Ast.Minus ->
      (match right with
       | IInt n when fits12 (-n) ->
         Emit.addi e Emit.Reg.a0 Emit.Reg.t0 (-n);
         Ok ()
       | _ ->
         Result.bind (gen_immexpr e globals env right Emit.Reg.t1) (fun () ->
           Emit.sub e Emit.Reg.a0 Emit.Reg.t0 Emit.Reg.t1;
           Ok ()))
    | Ast.Times ->
      Result.bind (gen_immexpr e globals env right Emit.Reg.t1) (fun () ->
        Emit.mul e Emit.Reg.a0 Emit.Reg.t0 Emit.Reg.t1;
        Ok ())
    | Ast.Lt ->
      Result.bind (gen_immexpr e globals env right Emit.Reg.t1) (fun () ->
        Emit.slt e Emit.Reg.a0 Emit.Reg.t0 Emit.Reg.t1;
        Ok ()))
;;

(* gen_aexpr, gen_fcexpr are mutually recursive *)
let rec gen_aexpr check_heap e table globals env aexpr d =
  match aexpr with
  | ACExpr cexpr -> gen_fcexpr check_heap e table globals env cexpr d
  | ALet (name, rhs, body) ->
      Result.bind
        (gen_fcexpr check_heap e table globals env rhs d)
        (fun () ->
           Emit.sd e Emit.Reg.a0 Emit.Reg.sp (d * 8);
           gen_aexpr check_heap e table globals ((name, d) :: env) body (d + 1))

and gen_fcexpr check_heap e table globals env cexpr d =
  match cexpr with
  | CImm imm -> gen_immexpr e globals env imm Emit.Reg.a0
  | CBinop (op, left, right) -> gen_cbinop e globals env op left right
  | CIf (c, t, e_expr) -> gen_cif check_heap e table globals env c t e_expr d
  | CPartialApply (label, args) -> gen_cpartial check_heap e table globals env label args
  | CCall (label, args) -> gen_ccall e table globals env label args
  | CApply (f, x) -> gen_capply e table globals env f x
and gen_ccall e table globals env label args =
  Result.bind (find_arity table label) (fun arity ->
    if List.length args <> arity
    then Error (Printf.sprintf "CCall %s: expected %d args, got %d" label arity (List.length args))
    else
      let rec load_args regs args =
        match args, regs with
        | [], _ -> Ok ()
        | arg :: rest, reg :: regs' ->
          Result.bind (gen_immexpr e globals env arg reg) (fun () ->
            load_args regs' rest)
        | _, [] -> Error "too many arguments"
      in
      Result.bind (load_args Emit.Reg.arg_regs args) (fun () ->
        match List.assoc_opt label table with
        | Some _ ->
          Emit.call e (function_name label);
          Ok ()
        | None when label = "print_int" ->
          Emit.call e "print_int";
          Ok ()
        | None -> Error ("unknown label: " ^ label)))

and gen_cif check_heap e table globals env c t_expr e_expr d =
  let label_else = Emit.fresh_label e in
  let label_end = Emit.fresh_label e in
  Result.bind (gen_immexpr e globals env c Emit.Reg.t0) (fun () ->
    Emit.beqz e Emit.Reg.t0 label_else;
    Result.bind (gen_aexpr check_heap e table globals env t_expr d) (fun () ->
      Emit.j e label_end;
      Emit.emit_label e label_else;
      Result.bind
        (gen_aexpr check_heap e table globals env e_expr d)
        (fun () ->
           Emit.emit_label e label_end;
           Ok ())))

and gen_capply e table globals env f x =
  match f with
  | IVar name ->
    (match resolve env globals name with
     | Ok RBuiltin ->
       Result.bind (gen_immexpr e globals env x Emit.Reg.a0) (fun () ->
         Emit.call e "print_int";
         Ok ())
     | Ok (RLocal slot) ->
       Emit.ld e Emit.Reg.a0 Emit.Reg.sp (slot * 8);
       Result.bind (gen_immexpr e globals env x Emit.Reg.a1) (fun () ->
         Emit.call e "ml_apply";
         Ok ())
     | Ok (RGlobal name) ->
       Emit.la e Emit.Reg.a0 (global_name name);
       Emit.ld e Emit.Reg.a0 Emit.Reg.a0 0;
       Result.bind (gen_immexpr e globals env x Emit.Reg.a1) (fun () ->
         Emit.call e "ml_apply";
         Ok ())
     | Error e -> Error e)
  | _ ->
    Result.bind (gen_immexpr e globals env f Emit.Reg.a0) (fun () ->
      Result.bind (gen_immexpr e globals env x Emit.Reg.a1) (fun () ->
        Emit.call e "ml_apply";
        Ok ()))

and gen_cpartial check_heap e table globals env label args =
  Result.bind (find_arity table label) (fun arity ->
    let k = arity - 1 in
    if List.length args <> k
    then Error (Printf.sprintf "CPartialApply %s: expected %d args, got %d" label k (List.length args))
    else if label = "print_int" && not (List.mem_assoc label table)
    then (
      (* builtin print_int: use closure_print_int, no allocation *)
      Emit.la e Emit.Reg.a0 "closure_print_int";
      Ok ())
    else (
      let size = align16 (16 + (8 * k)) in
      Emit.mv e Emit.Reg.a0 Emit.Reg.s10;
      Emit.addi e Emit.Reg.t3 Emit.Reg.s10 size;
      if check_heap then Emit.blt e Emit.Reg.s11 Emit.Reg.t3 "ml_oom";
      Emit.mv e Emit.Reg.s10 Emit.Reg.t3;
      let code_sym = function_name label in
      Emit.la e Emit.Reg.t0 code_sym;
      Emit.sd e Emit.Reg.t0 Emit.Reg.a0 0;
      Emit.li64 e Emit.Reg.t0 (Int64.of_int k);
      Emit.sd e Emit.Reg.t0 Emit.Reg.a0 8;
      let rec store_captures i = function
        | [] -> Ok ()
        | arg :: rest ->
          Result.bind (gen_immexpr e globals env arg Emit.Reg.t0) (fun () ->
            Emit.sd e Emit.Reg.t0 Emit.Reg.a0 (16 + (8 * i));
            store_captures (i + 1) rest)
      in
      store_captures 0 args))
;;

let gen_function check_heap e table globals (decl : code_decl)
  : (unit, string) Result.t
  =
  let frame = analyze decl in
  let mangled = function_name decl.label in
  Emit.emit_directive e (Globl mangled);
  Emit.emit_label e mangled;
  (* Prologue *)
  if frame.frame_size > 0
  then
    if fits12 (-frame.frame_size)
    then Emit.addi e Emit.Reg.sp Emit.Reg.sp (-frame.frame_size)
    else (
      Emit.li64 e Emit.Reg.t6 (Int64.of_int frame.frame_size);
      Emit.sub e Emit.Reg.sp Emit.Reg.sp Emit.Reg.t6);
  if frame.needs_ra
  then Emit.sd e Emit.Reg.ra Emit.Reg.sp (frame.slots_needed * 8);
  (* Store parameters *)
  let rec store_params regs = function
    | [] -> Ok ()
    | (_, slot) :: rest ->
      (match regs with
       | [] -> Error "too many parameters"
       | reg :: regs' ->
         Emit.sd e reg Emit.Reg.sp (slot * 8);
         store_params regs' rest)
  in
  Result.bind (store_params Emit.Reg.arg_regs frame.param_slots) (fun () ->
    let env = frame.param_slots in
    let num_params = List.length decl.parameters in
    Result.bind
      (gen_aexpr check_heap e table globals env decl.body num_params)
      (fun () ->
         (* Epilogue *)
         if frame.needs_ra
         then Emit.ld e Emit.Reg.ra Emit.Reg.sp (frame.slots_needed * 8);
         if frame.frame_size > 0
         then
           if fits12 frame.frame_size
           then Emit.addi e Emit.Reg.sp Emit.Reg.sp frame.frame_size
           else (
             Emit.li64 e Emit.Reg.t6 (Int64.of_int frame.frame_size);
             Emit.add e Emit.Reg.sp Emit.Reg.sp Emit.Reg.t6);
         Emit.ret e;
         Ok ()))
;;

let gen_f_main check_heap e table globals bindings =
  let max_slots = List.fold_left (fun acc b -> max acc (count_alet b.body)) 0 bindings in
  let needs_ra = List.exists (fun b -> has_call b.body) bindings in
  let frame_size = align16 ((8 * max_slots) + if needs_ra then 8 else 0) in
  let mangled = "f_main" in
  Emit.emit_directive e (Globl mangled);
  Emit.emit_label e mangled;
  (* Prologue *)
  if frame_size > 0
  then
    if fits12 (-frame_size)
    then Emit.addi e Emit.Reg.sp Emit.Reg.sp (-frame_size)
    else (
      Emit.li64 e Emit.Reg.t6 (Int64.of_int frame_size);
      Emit.sub e Emit.Reg.sp Emit.Reg.sp Emit.Reg.t6);
  if needs_ra then Emit.sd e Emit.Reg.ra Emit.Reg.sp (max_slots * 8);
  (* Generate each binding *)
  let rec gen_all = function
    | [] -> Ok ()
    | { name; body } :: rest ->
      Result.bind (gen_aexpr check_heap e table globals [] body 0) (fun () ->
        Emit.la e Emit.Reg.t2 (global_name name);
        Emit.sd e Emit.Reg.a0 Emit.Reg.t2 0;
        gen_all rest)
  in
  Result.bind (gen_all bindings) (fun () ->
    (* Epilogue *)
    if needs_ra then Emit.ld e Emit.Reg.ra Emit.Reg.sp (max_slots * 8);
    if frame_size > 0
    then
      if fits12 frame_size
      then Emit.addi e Emit.Reg.sp Emit.Reg.sp frame_size
      else (
        Emit.li64 e Emit.Reg.t6 (Int64.of_int frame_size);
        Emit.add e Emit.Reg.sp Emit.Reg.sp Emit.Reg.t6);
    Emit.ret e;
    Ok ())
;;

(* ---------- Main entry ---------- *)

let generate ?(check_heap = false) program =
  Result.bind (build_arities program) (fun table ->
    let globals = List.map (fun b -> b.name) program.bindings in
    Result.bind (check_program program table) (fun () ->
      let e = Emit.create () in
      Emit.emit_directive e Text;
      let rec gen_functions (funcs : code_decl list) : (unit, string) Result.t =
        match funcs with
        | [] -> Ok ()
        | d :: rest ->
          Result.bind (gen_function check_heap e table globals d) (fun () ->
            gen_functions rest)
      in
      Result.bind (gen_functions program.functions) (fun () ->
        Result.bind
          (gen_f_main check_heap e table globals program.bindings)
          (fun () ->
             (* Emit .bss for globals *)
             let items = Emit.flush e in
             let asm = Asm_printer.print_items items in
             let bss =
               if globals = []
               then ""
               else
                 Printf.sprintf
                   "\n.bss\n.balign 8\n%s"
                   (String.concat
                      "\n"
                      (List.map (fun name -> global_name name ^ ": .skip 8") globals))
             in
             Ok (Runtime.text ^ "\n" ^ asm ^ bss ^ "\n")))))
;;
