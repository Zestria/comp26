[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open Common
module Anf = SchonfinkelML_middleend.Anf

[@@@zanuda "-mutability_check"]

module SSet = Set.Make (String)
module SMap = Map.Make (String)

module Allocator = struct
  open Anf

  (*
    Using the following formulae for liveness analysis:

    In(n) = Use(n) \cup (Out(n)\Def(n))
    Out(n) = U_{s \in succ(n)} In(s)

    , where n is block in CFG/ANF
    *)
  module SSet = Set.Make (String)

  type block_entry =
    { mutable in_live : SSet.t
    ; mutable out_live : SSet.t
    ; use : SSet.t
    ; def : SSet.t
    }

  type block =
    (* We use aexpr in LetExpr because the blocks are built from ANF,
       so if there is intermediate variables in aexpr,
       we just use temp register in codegen *)
    | LetExpr of block_entry * string * aexpr * block
    | IfExpr of block_entry * immexpr * block * block
    | Final of block_entry * cexpr

  let pp_entry ppf entry =
    let pp_set ppf set =
      let pp_sep ppf () = Format.fprintf ppf ",@ " in
      Format.fprintf
        ppf
        "{@[<hov 2>%a@]}"
        (Format.pp_print_seq ~pp_sep Format.pp_print_string)
        (SSet.to_seq set)
    in
    Format.fprintf
      ppf
      "In: %a; Out: %a; Use: %a; Def: %a\n"
      pp_set
      entry.in_live
      pp_set
      entry.out_live
      pp_set
      entry.use
      pp_set
      entry.def
  ;;

  let rec pp ppf block =
    match block with
    | LetExpr (entry, var, aexpr, block) ->
      Format.fprintf
        ppf
        "[Entry: %a; Name: %s; Expr: %a -> \n%a"
        pp_entry
        entry
        var
        pp_aexpr
        aexpr
        pp
        block
    | IfExpr (entry, immexpr, block0, block1) ->
      Format.fprintf
        ppf
        "Entry: %a; Expr: %a Then:\n\t %a; Else:\n\t %a\n"
        pp_entry
        entry
        pp_immexpr
        immexpr
        pp
        block0
        pp
        block1
    | Final (entry, cexpr) ->
      Format.fprintf ppf "Entry: %a; Expr: %a\n" pp_entry entry pp_cexpr cexpr
  ;;

  let vars_of_immexpr = function
    | ImmId name -> SSet.singleton name
    | ImmNum _ | ImmBool _ | ImmUnit -> SSet.empty
  ;;

  let vars_of_cexpr = function
    | CBinop (_, lhs, rhs) -> SSet.union (vars_of_immexpr lhs) (vars_of_immexpr rhs)
    | CImmExpr imm -> vars_of_immexpr imm
    | CIfExpr (cond, _, _) -> vars_of_immexpr cond
    | CApp (fn, arg, args) ->
      List.fold_left
        (fun acc imm -> SSet.union acc (vars_of_immexpr imm))
        (vars_of_immexpr fn)
        (arg :: args)
    | CAbstr _ -> SSet.empty
  ;;

  let rec analyze_aexpr = function
    | ALet (flag, name, rhs, body) ->
      let live_body = analyze_aexpr body in
      let live_rhs = analyze_aexpr rhs in
      let live_before = SSet.union live_rhs (SSet.remove name live_body) in
      live_before
    | ACExpr (CIfExpr (cond, then_branch, else_branch)) ->
      let then_live = analyze_aexpr then_branch in
      let else_live = analyze_aexpr else_branch in
      SSet.union (vars_of_immexpr cond) (SSet.union then_live else_live)
    | ACExpr (CAbstr _) -> SSet.empty
    | ACExpr cexpr -> vars_of_cexpr cexpr
  ;;

  let rec analyze = function
    | Final (entry, cexpr) ->
      let live = vars_of_cexpr cexpr in
      entry.in_live <- live;
      entry.out_live <- SSet.empty;
      live
    | LetExpr (entry, name, rhs, next) ->
      let live_after = analyze next in
      let live_before = SSet.union (analyze_aexpr rhs) (SSet.remove name live_after) in
      entry.in_live <- live_before;
      entry.out_live <- live_after;
      live_before
    | IfExpr (entry, cond, then_branch, else_branch) ->
      let then_live = analyze then_branch in
      let else_live = analyze else_branch in
      let live = SSet.union (vars_of_immexpr cond) (SSet.union then_live else_live) in
      entry.in_live <- live;
      entry.out_live <- SSet.union then_live else_live;
      live
  ;;

  let rec block_of_anf = function
    | ALet (_, name, rhs, body) ->
      LetExpr
        ( { in_live = SSet.empty
          ; out_live = SSet.empty
          ; use = analyze_aexpr rhs
          ; def = SSet.singleton name
          }
        , name
        , rhs
        , block_of_anf body )
    | ACExpr (CIfExpr (cond, then_branch, else_branch)) ->
      IfExpr
        ( { in_live = SSet.empty
          ; out_live = SSet.empty
          ; use = vars_of_immexpr cond
          ; def = SSet.empty
          }
        , cond
        , block_of_anf then_branch
        , block_of_anf else_branch )
    | ACExpr cexpr ->
      Final
        ( { in_live = SSet.empty
          ; out_live = SSet.empty
          ; use = vars_of_cexpr cexpr
          ; def = SSet.empty
          }
        , cexpr )
  ;;

  let live_in = function
    | Final (entry, _) | LetExpr (entry, _, _, _) | IfExpr (entry, _, _, _) ->
      entry.in_live
  ;;

  let rec iterate block =
    let update entry out_live =
      let in_live = SSet.union entry.use (SSet.diff out_live entry.def) in
      let changed =
        (not (SSet.equal entry.in_live in_live))
        || not (SSet.equal entry.out_live out_live)
      in
      { entry with in_live; out_live }, changed
    in
    match block with
    | Final (entry, cexpr) ->
      let entry, changed = update entry SSet.empty in
      Final (entry, cexpr), changed
    | LetExpr (entry, name, rhs, next) ->
      let next, changed_next = iterate next in
      let entry, changed_entry = update entry (live_in next) in
      LetExpr (entry, name, rhs, next), changed_next || changed_entry
    | IfExpr (entry, cond, then_branch, else_branch) ->
      let then_branch, changed_then = iterate then_branch in
      let else_branch, changed_else = iterate else_branch in
      let out_live = SSet.union (live_in then_branch) (live_in else_branch) in
      let entry, changed_entry = update entry out_live in
      ( IfExpr (entry, cond, then_branch, else_branch)
      , changed_then || changed_else || changed_entry )
  ;;

  let rec fixpoint_liveness block =
    let block, changed = iterate block in
    if changed then fixpoint_liveness block else block
  ;;

  let register_pool = [ S1; S2; S3; S4; S5; S6; S7; S8; S9; S10; S11 ]
  let register_count = List.length register_pool
  let registers n = Phys (List.nth register_pool (n mod register_count))

  type allocation =
    { map : operand SMap.t
    ; spilled : SSet.t
    ; slots : int
    ; saved : reg list
    }

  type program =
    { global : allocation
    ; functions : allocation SMap.t
    }

  let allocation_of_map map =
    let spilled, slots =
      SMap.fold
        (fun var operand (spilled, slots) ->
           match operand with
           | Spill slot -> SSet.add var spilled, max (slot + 1) slots
           | Phys _ -> spilled, slots)
        map
        (SSet.empty, 0)
    in
    let saved =
      SMap.fold
        (fun _ operand saved ->
           match operand with
           | Phys reg when List.mem reg callee_saved -> reg :: saved
           | Phys _ | Spill _ -> saved)
        map
        []
      |> List.sort_uniq compare
    in
    { map; spilled; slots; saved }
  ;;

  type state =
    { map : operand SMap.t
    ; active : (string * operand) list
    ; free : operand list
    ; free_slots : int list
    ; next_slot : int
    }

  let allocate_program (scope : aexpr) : program =
    let initial map =
      { map
      ; active = []
      ; free = List.init register_count registers
      ; free_slots = []
      ; next_slot = 0
      }
    in
    let release state (_, operand) =
      match operand with
      | Phys _ -> { state with free = operand :: state.free }
      | Spill slot -> { state with free_slots = slot :: state.free_slots }
    in
    let helper reserved { out_live; _ } state =
      let live = SSet.union out_live reserved in
      let dead, active =
        List.partition (fun (var, _) -> not (SSet.mem var live)) state.active
      in
      List.fold_left release { state with active } dead
    in
    let allocate name state =
      let operand, state =
        match state.free, state.free_slots with
        | reg :: rest, _ -> reg, { state with free = rest }
        | [], slot :: rest -> Spill slot, { state with free_slots = rest }
        | [], [] -> Spill state.next_slot, { state with next_slot = state.next_slot + 1 }
      in
      { state with
        map = SMap.add name operand state.map
      ; active = (name, operand) :: state.active
      }
    in
    let rec loop reserved state = function
      | Final (entry, _) -> helper reserved entry state, []
      | LetExpr (entry, name, rhs, next) ->
        let state = helper reserved entry state in
        (match rhs with
         | ACExpr (CAbstr _) ->
           let state, lambdas = loop reserved state next in
           state, (name, rhs) :: lambdas
         | _ ->
           let state = allocate name state in
           loop reserved state next)
      | IfExpr (entry, _, then_branch, else_branch) ->
        let state = helper reserved entry state in
        let then_state, lambdas =
          loop (SSet.union reserved (live_in else_branch)) state then_branch
        in
        let state, else_lambdas =
          loop reserved { state with map = then_state.map } else_branch
        in
        state, lambdas @ else_lambdas
    in
    let scan map expr =
      let state, lambdas =
        loop SSet.empty (initial map) (expr |> block_of_anf |> fixpoint_liveness)
      in
      state.map, lambdas
    in
    let rec region map expr =
      let map, lambdas = scan map expr in
      let nested =
        List.concat_map (fun (name, lambda) -> function_region name lambda) lambdas
      in
      allocation_of_map map, nested
    and function_region name lambda =
      let rec aux map registers = function
        | ACExpr (CAbstr (param, body)) ->
          (match registers with
           | reg :: rest -> aux (SMap.add param (Phys reg) map) rest body
           | [] -> aux map [] body)
        | body -> region map body
      in
      let allocation, nested = aux SMap.empty arg_registers lambda in
      (name, allocation) :: nested
    in
    let global, functions = region SMap.empty scope in
    { global; functions = SMap.of_list functions }
  ;;
end
