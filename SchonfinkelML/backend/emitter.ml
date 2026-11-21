[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open Common
module Anf = SchonfinkelML_middleend.Anf
module SMap = Map.Make (String)
module Regalloc = Allocator.Allocator

type symbol_entry =
  | Reg of operand
  | Function of int

type item =
  | Instruction of instr
  | Label of string

let empty_frame : Regalloc.allocation =
  { map = SMap.empty; spilled = Regalloc.SSet.empty; slots = 0; saved = [] }
;;

let empty_program : Regalloc.program = { global = empty_frame; functions = SMap.empty }

module Monad = struct
  type state =
    { current_rev : item list
    ; functions_rev : item list list
    ; fresh_counter : int
    ; allocation : Regalloc.program
    ; frame : Regalloc.allocation
    ; env : symbol_entry SMap.t
    }

  type 'a t = state -> ('a * state, error) result

  let return (x : 'a) : 'a t = fun state -> Ok (x, state)

  let bind (m : 'a t) (f : 'a -> 'b t) : 'b t =
    fun state ->
    match m state with
    | Error e -> Error e
    | Ok (x, state) -> f x state
  ;;

  let ( let* ) = bind
  let ( >>= ) = bind

  let emit (instruction : instr checked) : unit t =
    fun state ->
    match instruction with
    | Error e -> Error e
    | Ok instruction ->
      Ok ((), { state with current_rev = Instruction instruction :: state.current_rev })
  ;;

  let error e = fun _state -> Error e

  let label (name : string) : unit t =
    fun state ->
    if String.trim name = ""
    then Error (Invalid_label name)
    else Ok ((), { state with current_rev = Label name :: state.current_rev })
  ;;

  let function_ (name : string) (body : unit t) : unit t =
    fun state ->
    if String.trim name = ""
    then Error (Invalid_label name)
    else (
      let frame =
        match SMap.find_opt name state.allocation.functions with
        | Some frame -> frame
        | None -> state.frame
      in
      let isolated_state = { state with current_rev = []; frame } in
      let function_body =
        let* () = label name in
        body
      in
      match function_body isolated_state with
      | Error e -> Error e
      | Ok ((), compiled_state) ->
        let function_code = List.rev compiled_state.current_rev in
        Ok
          ( ()
          , { state with
              functions_rev = function_code :: compiled_state.functions_rev
            ; fresh_counter = compiled_state.fresh_counter
            } ))
  ;;

  let run (program : unit t) : (item list, error) result =
    let initial_state =
      { current_rev = []
      ; functions_rev = []
      ; fresh_counter = 0
      ; allocation = empty_program
      ; frame = empty_frame
      ; env = SMap.empty
      }
    in
    match program initial_state with
    | Error e -> Error e
    | Ok ((), final_state) ->
      let main_code = Label "_start" :: List.rev final_state.current_rev in
      let functions = List.concat (List.rev final_state.functions_rev) in
      Ok (main_code @ functions)
  ;;

  let fresh_label (prefix : string) : string t =
    fun state ->
    let n = state.fresh_counter in
    Ok (Printf.sprintf "%s_%d" prefix n, { state with fresh_counter = n + 1 })
  ;;

  let allocate_registers (anf : Anf.aexpr) : unit t =
    fun state ->
    let allocation = Regalloc.allocate_program anf in
    Ok ((), { state with allocation; frame = allocation.global })
  ;;

  let current_frame : Regalloc.allocation t = fun state -> Ok (state.frame, state)
  let get_env : symbol_entry SMap.t t = fun state -> Ok (state.env, state)

  let set_env (env : symbol_entry SMap.t) : unit t =
    fun state -> Ok ((), { state with env })
  ;;

  let update_env (f : symbol_entry SMap.t -> symbol_entry SMap.t) : unit t =
    fun state -> Ok ((), { state with env = f state.env })
  ;;

  let alloc (var : string) : operand t =
    fun state ->
    match SMap.find_opt var state.frame.map with
    | Some operand -> Ok (operand, state)
    | None -> Error (Unsupported (Printf.sprintf "no register for %s" var))
  ;;

  let rec map_m f = function
    | [] -> return []
    | x :: xs ->
      let* y = f x in
      let* ys = map_m f xs in
      return (y :: ys)
  ;;

  let iteri_m f l =
    snd
      (List.fold_left (fun (i, m) x -> i + 1, bind m (fun () -> f i x)) (0, return ()) l)
  ;;
end

let align16 n = (n + 15) land lnot 15
let spill_offset slot = 8 * slot
let saved_offset size index = size - 24 - (8 * index)

let frame_size (frame : Regalloc.allocation) =
  align16 (8 * (frame.slots + List.length frame.saved + 2))
;;

let rec get_all_variables acc len_acc = function
  | Anf.ACExpr (CAbstr (v, body)) -> get_all_variables (v :: acc) (len_acc + 1) body
  | t -> acc, t, len_acc
;;

let rec combine l1 l2 =
  match l1, l2 with
  | [], [] -> []
  | a1 :: l1, a2 :: l2 -> (a1, a2) :: combine l1 l2
  | _, _ -> []
;;

let rec collect_top_functions acc = function
  | Anf.ALet
      ( SchonfinkelML_frontend.Common.Recursive
      , name
      , Anf.ACExpr (Anf.CAbstr (v, rhs))
      , body ) ->
    let _, _, count = get_all_variables [ v ] 1 rhs in
    collect_top_functions ((name, count) :: acc) body
  | _ -> List.rev acc
;;

let get_rtl anf =
  let open Monad in
  let materialize temp imm =
    match imm with
    | Anf.ImmNum n ->
      let* () = emit (li temp n) in
      return temp
    | Anf.ImmBool b ->
      let* () = emit (li temp (Bool.to_int b)) in
      return temp
    | Anf.ImmUnit ->
      let* () = emit (li temp 0) in
      return temp
    | Anf.ImmId name ->
      let* env = get_env in
      (match SMap.find_opt name env with
       | Some (Reg (Phys reg)) -> return (Phys reg)
       | Some (Reg (Spill slot)) ->
         let* () = emit (ld temp (Phys S0) (spill_offset slot)) in
         return temp
       | Some (Function _) ->
         let* () = emit (la temp name) in
         return temp
       | None -> error Symbol_table_error)
  in
  let move dst src =
    match dst with
    | Phys _ -> emit (mv dst src)
    | Spill slot -> emit (sd src (Phys S0) (spill_offset slot))
  in
  let store_result dst = if dst = Phys A0 then return () else move dst (Phys A0) in
  let caller_saved_operands = List.map (fun r -> Phys r) caller_saved in
  let live_caller_saved dst =
    let* env = get_env in
    let acc =
      SMap.fold
        (fun _ entry acc ->
           match entry with
           | Reg r
             when r <> dst
                  && r <> Phys RA
                  && List.mem r caller_saved_operands
                  && not (List.mem r acc) -> r :: acc
           | _ -> acc)
        env
        []
    in
    return acc
  in
  let compile_call dst f args =
    let* saved = live_caller_saved dst in
    let args_bytes = 8 * List.length args in
    let frame = align16 (args_bytes + (8 * List.length saved)) in
    let* () = emit (addi (Phys SP) (Phys SP) (-frame)) in
    let* () =
      iteri_m
        (fun i arg ->
           let* operand = materialize (Phys T0) arg in
           emit (sd operand (Phys SP) (8 * i)))
        args
    in
    let* () =
      iteri_m (fun j reg -> emit (sd reg (Phys SP) (args_bytes + (8 * j)))) saved
    in
    let* () =
      iteri_m
        (fun i _ -> emit (ld (Phys (List.nth arg_registers i)) (Phys SP) (8 * i)))
        args
    in
    let* () = emit (call f) in
    let* () = store_result dst in
    let* () =
      iteri_m (fun j reg -> emit (ld reg (Phys SP) (args_bytes + (8 * j)))) saved
    in
    emit (addi (Phys SP) (Phys SP) frame)
  in
  let compile_mk_closure dst f arity args =
    let* saved = live_caller_saved dst in
    let caps_bytes = 16 * List.length args in
    let frame = align16 (caps_bytes + (8 * List.length saved)) in
    let* () = emit (addi (Phys SP) (Phys SP) (-frame)) in
    let* () =
      iteri_m
        (fun i arg ->
           let* operand = materialize (Phys T0) arg in
           let* () = emit (sd (Phys Zero) (Phys SP) (16 * i)) in
           emit (sd operand (Phys SP) ((16 * i) + 8)))
        args
    in
    let* () =
      iteri_m (fun j reg -> emit (sd reg (Phys SP) (caps_bytes + (8 * j)))) saved
    in
    let* () = emit (la (Phys A0) f) in
    let* () = emit (li (Phys A1) arity) in
    let* () = emit (li (Phys A2) (List.length args)) in
    let* () = emit (mv (Phys A3) (Phys SP)) in
    let* () = emit (call "schoml_closure_make") in
    let* () = store_result dst in
    let* () =
      iteri_m (fun j reg -> emit (ld reg (Phys SP) (caps_bytes + (8 * j)))) saved
    in
    emit (addi (Phys SP) (Phys SP) frame)
  in
  let compile_apply_closure dst f args =
    let n = List.length args in
    if n > 2
    then error (Unsupported "apply with more than 2 arguments")
    else
      let* saved = live_caller_saved dst in
      let args_bytes = 8 * (1 + n) in
      let frame = align16 (args_bytes + (8 * List.length saved)) in
      let* () = emit (addi (Phys SP) (Phys SP) (-frame)) in
      let* () =
        let* operand = materialize (Phys T0) f in
        emit (sd operand (Phys SP) 0)
      in
      let* () =
        iteri_m
          (fun i arg ->
             let* operand = materialize (Phys T0) arg in
             emit (sd operand (Phys SP) (8 * (i + 1))))
          args
      in
      let* () =
        iteri_m (fun j reg -> emit (sd reg (Phys SP) (args_bytes + (8 * j)))) saved
      in
      let* () = emit (ld (Phys A0) (Phys SP) 0) in
      let* () =
        iteri_m
          (fun i _ ->
             emit (ld (Phys (List.nth arg_registers (i + 1))) (Phys SP) (8 * (i + 1))))
          args
      in
      let* () =
        emit (call (if n = 1 then "schoml_closure_apply1" else "schoml_closure_apply2"))
      in
      let* () = store_result dst in
      let* () =
        iteri_m (fun j reg -> emit (ld reg (Phys SP) (args_bytes + (8 * j)))) saved
      in
      emit (addi (Phys SP) (Phys SP) frame)
  in
  let emit_prologue (frame : Regalloc.allocation) =
    let size = frame_size frame in
    let* () = emit (addi (Phys SP) (Phys SP) (-size)) in
    let* () = emit (sd (Phys RA) (Phys SP) (size - 8)) in
    let* () = emit (sd (Phys S0) (Phys SP) (size - 16)) in
    let* () =
      iteri_m
        (fun i reg -> emit (sd (Phys reg) (Phys SP) (saved_offset size i)))
        frame.saved
    in
    emit (mv (Phys S0) (Phys SP))
  in
  let emit_epilogue (frame : Regalloc.allocation) =
    let size = frame_size frame in
    let* () =
      iteri_m
        (fun i reg -> emit (ld (Phys reg) (Phys SP) (saved_offset size i)))
        frame.saved
    in
    let* () = emit (ld (Phys S0) (Phys SP) (size - 16)) in
    let* () = emit (ld (Phys RA) (Phys SP) (size - 8)) in
    emit (addi (Phys SP) (Phys SP) size)
  in
  let compile_tail_apply_closure _dst f args =
    let n = List.length args in
    if n > 2
    then error (Unsupported "apply with more than 2 arguments")
    else (
      let staging = align16 (8 * (1 + n)) in
      let* tail_label = fresh_label "closure_tail" in
      let* () = emit (addi (Phys SP) (Phys SP) (-staging)) in
      let* () =
        let* operand = materialize (Phys T0) f in
        emit (sd operand (Phys SP) 0)
      in
      let* () =
        iteri_m
          (fun i arg ->
             let* operand = materialize (Phys T0) arg in
             emit (sd operand (Phys SP) (8 * (i + 1))))
          args
      in
      (* Checking tags using AND operation to check LSB *)
      let* () = emit (ld (Phys T0) (Phys SP) 0) in
      let* () = emit (andi (Phys T1) (Phys T0) 1) in
      let* () = emit (bne (Phys T1) (Phys Zero) tail_label) in
      let* () =
        iteri_m
          (fun i _ -> emit (ld (Phys (List.nth arg_registers i)) (Phys SP) (8 * (i + 1))))
          args
      in
      let* () = emit (addi (Phys SP) (Phys SP) staging) in
      let* frame = current_frame in
      let* () = emit_epilogue frame in
      let* () = emit (jalr (Phys Zero) (Phys T0) 0) in
      let* () = label tail_label in
      let* () = emit (ld (Phys A0) (Phys SP) 0) in
      let* () =
        iteri_m
          (fun i _ ->
             emit (ld (Phys (List.nth arg_registers (i + 1))) (Phys SP) (8 * (i + 1))))
          args
      in
      let* () = emit (addi (Phys SP) (Phys SP) staging) in
      let* () = emit_epilogue frame in
      emit (j (if n = 1 then "schoml_closure_apply1" else "schoml_closure_apply2")))
  in
  let compile_binop dst op lhs rhs =
    let* rs1 = materialize (Phys T0) lhs in
    let* rs2 = materialize (Phys T1) rhs in
    let target =
      match dst with
      | Phys _ -> dst
      | Spill _ -> Phys T2
    in
    let* () =
      match op with
      | "+" -> emit (add target rs1 rs2)
      | "-" -> emit (sub target rs1 rs2)
      | "*" -> emit (mul target rs1 rs2)
      | "/" -> emit (div target rs1 rs2)
      | "mod" -> emit (rem target rs1 rs2)
      | "land" | "&&" -> emit (and_ target rs1 rs2)
      | "lor" | "||" -> emit (or_ target rs1 rs2)
      | "lxor" -> emit (xor target rs1 rs2)
      | "lsl" -> emit (sll target rs1 rs2)
      | "lsr" -> emit (srl target rs1 rs2)
      | "asr" -> emit (sra target rs1 rs2)
      | "=" ->
        let* () = emit (xor target rs1 rs2) in
        emit (sltiu target target 1)
      | "<>" ->
        let* () = emit (xor target rs1 rs2) in
        emit (sltu target (Phys Zero) target)
      | "<" -> emit (slt target rs1 rs2)
      | ">" -> emit (slt target rs2 rs1)
      | "<=" ->
        let* () = emit (slt target rs2 rs1) in
        emit (xori target target 1)
      | ">=" ->
        let* () = emit (slt target rs1 rs2) in
        emit (xori target target 1)
      | _ -> error (Unsupported "binop")
    in
    match dst with
    | Phys _ -> return ()
    | Spill slot -> emit (sd target (Phys S0) (spill_offset slot))
  in
  let compile_tail_call f args =
    let staging_size = align16 (8 * List.length args) in
    let* () = emit (addi (Phys SP) (Phys SP) (-staging_size)) in
    let* () =
      iteri_m
        (fun i arg ->
           let* operand = materialize (Phys T0) arg in
           emit (sd operand (Phys SP) (8 * i)))
        args
    in
    let* () =
      iteri_m
        (fun i _ -> emit (ld (Phys (List.nth arg_registers i)) (Phys SP) (8 * i)))
        args
    in
    let* () = emit (addi (Phys SP) (Phys SP) staging_size) in
    let* frame = current_frame in
    let* () = emit_epilogue frame in
    let* () = emit (la (Phys T0) f) in
    emit (jalr (Phys Zero) (Phys T0) 0)
  in
  let start_frame (frame : Regalloc.allocation) =
    let size = align16 (8 * frame.slots) in
    if size = 0
    then return ()
    else
      let* () = emit (addi (Phys SP) (Phys SP) (-size)) in
      emit (mv (Phys S0) (Phys SP))
  in
  let rec compile_aexpr dst ~tail =
    let open Anf in
    function
    | ALet (_, name, ACExpr (CAbstr (v, rhs)), body) ->
      let* env = get_env in
      let fvs =
        VarSet.filter
          (fun x ->
             x <> name
             &&
             match SMap.find_opt x env with
             | Some (Function _) -> false
             | _ -> true)
          (fv_aexpr (ACExpr (CAbstr (v, rhs))))
      in
      if not (VarSet.is_empty fvs)
      then
        let* reg = alloc name in
        let* () = update_env (fun env -> SMap.add name (Reg reg) env) in
        let* () = compile_aexpr reg ~tail:false (ACExpr (CAbstr (v, rhs))) in
        compile_aexpr dst ~tail body
      else (
        let vars, func_body, count = get_all_variables [ v ] 1 rhs in
        let* () = update_env (fun env -> SMap.add name (Function count) env) in
        let* env = get_env in
        let new_env =
          List.fold_left
            (fun env (var, reg) -> SMap.add var (Reg (Phys reg)) env)
            env
            (combine (List.rev vars) arg_registers)
        in
        let* () = set_env new_env in
        let* () =
          function_
            name
            (let* frame = current_frame in
             let* () = emit_prologue frame in
             let* () = compile_aexpr (Phys A0) ~tail:true func_body in
             let* () = emit_epilogue frame in
             emit ret)
        in
        compile_aexpr dst ~tail body)
    | ALet (_, name, rhs, body) ->
      let* reg = alloc name in
      let* () = update_env (fun env -> SMap.add name (Reg reg) env) in
      let* () = compile_aexpr reg ~tail:false rhs in
      compile_aexpr dst ~tail body
    | ACExpr (CBinop (op, lhs, rhs)) -> compile_binop dst op lhs rhs
    | ACExpr (CImmExpr imm) ->
      let temp =
        match dst with
        | Phys _ -> dst
        | Spill _ -> Phys T0
      in
      let* src = materialize temp imm in
      if src = dst then return () else move dst src
    | ACExpr (CIfExpr (cond, then_branch, else_branch)) ->
      let* cond_reg = materialize (Phys T0) cond in
      let* else_lbl = fresh_label "if_else" in
      let* end_lbl = fresh_label "if_end" in
      let* () = emit (beq cond_reg (Phys Zero) else_lbl) in
      let* () = compile_aexpr dst ~tail then_branch in
      let* () = emit (jal (Phys Zero) end_lbl) in
      let* () = label else_lbl in
      let* () = compile_aexpr dst ~tail else_branch in
      let* () = label end_lbl in
      return ()
    | ACExpr (CAbstr (v, body)) -> error (Unsupported "closures")
    | ACExpr (CApp (ImmId f, y, [])) when f = "print_int" ->
      compile_call dst "schoml_print_int" [ y ]
    | ACExpr (CApp (head, y, z)) ->
      let args = y :: z in
      let* env = get_env in
      let arity_of f =
        match SMap.find_opt f env with
        | Some (Function n) -> Some n
        | _ -> None
      in
      (match Closures.classify ~arity_of head (List.length args) with
       | Closures.Direct f when tail -> compile_tail_call f args
       | Closures.Direct f -> compile_call dst f args
       | Closures.Partial (f, arity) -> compile_mk_closure dst f arity args
       | Closures.Over _ -> error (Unsupported "over-application")
       | Closures.Unknown when tail -> compile_tail_apply_closure dst head args
       | Closures.Unknown -> compile_apply_closure dst head args)
  in
  let top_functions = collect_top_functions [] anf in
  let initial_env =
    List.fold_left
      (fun env (name, arity) -> SMap.add name (Function arity) env)
      SMap.empty
      top_functions
  in
  (let* () = allocate_registers anf in
   let* frame = current_frame in
   let* () = start_frame frame in
   let* () = set_env initial_env in
   let* () = compile_aexpr (Phys T0) ~tail:false anf in
   let* () = emit (li (Phys A7) 94) in
   let* () = emit (mv (Phys A0) (Phys Zero)) in
   emit ecall)
  |> run
;;
