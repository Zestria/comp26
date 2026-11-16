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
      let live_before_rhs =
        match rhs with
        | ACExpr (CIfExpr (cond, then_branch, else_branch)) ->
          let then_live = analyze_aexpr then_branch in
          let else_live = analyze_aexpr else_branch in
          SSet.union (vars_of_immexpr cond) (SSet.union then_live else_live)
        | _ -> analyze_aexpr rhs
      in
      let live_before = SSet.union live_before_rhs (SSet.remove name live_after) in
      entry.in_live <- live_before;
      entry.out_live <- live_after;
      live_before
    | IfExpr (entry, cond, then_branch, else_branch) ->
      let then_live = analyze then_branch in
      let else_live = analyze else_branch in
      let live = SSet.union (vars_of_immexpr cond) (SSet.union then_live else_live) in
      entry.in_live <- live;
      entry.out_live <- SSet.empty;
      live
  ;;

  let rec block_of_anf = function
    | ALet (_, name, rhs, body) ->
      LetExpr
        ( { in_live = SSet.empty
          ; out_live = SSet.empty
          ; use = SSet.empty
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

  let rec iterate block =
    let update entry out_live =
      let in_live = SSet.union entry.use (SSet.diff out_live entry.def) in
      let changed =
        (not (SSet.equal entry.in_live in_live))
        || not (SSet.equal entry.out_live out_live)
      in
      { entry with in_live; out_live }, changed
    in
    let rec get_in = function
      | Final (entry, _) -> entry.in_live
      | LetExpr (entry, _, _, _) -> entry.in_live
      | IfExpr (entry, _, _, _) -> entry.in_live
    in
    match block with
    | Final (entry, cexpr) ->
      let entry, changed = update entry SSet.empty in
      Final (entry, cexpr), changed
    | LetExpr (entry, name, rhs, next) ->
      let next, changed_next = iterate next in
      let rhs_live = analyze_aexpr rhs in
      let out_live = SSet.union rhs_live (get_in next) in
      let entry, changed_entry = update entry out_live in
      LetExpr (entry, name, rhs, next), changed_next || changed_entry
    | IfExpr (entry, cond, then_branch, else_branch) ->
      let then_branch, changed_then = iterate then_branch in
      let else_branch, changed_else = iterate else_branch in
      let out_live = SSet.union (get_in then_branch) (get_in else_branch) in
      let entry, changed_entry =
        update entry (SSet.union (vars_of_immexpr cond) out_live)
      in
      ( IfExpr (entry, cond, then_branch, else_branch)
      , changed_then || changed_else || changed_entry )
  ;;

  let rec fixpoint_liveness block =
    let block, changed = iterate block in
    if changed then fixpoint_liveness block else block
  ;;

  let registers _n = Phys A0

  (* let allocate_registers (scope : aexpr) (map : result SMap.t) : result SMap.t = *)
  (*   let rec get_all_defs acc = function *)
  (*     | LetExpr (entry, _, _, block) -> get_all_defs (SSet.union acc entry.def) block *)
  (*     | IfExpr (entry, _, block0, block1) -> *)
  (*       get_all_defs (get_all_defs (SSet.union acc entry.def) block1) block0 *)
  (*     | Final (entry, _) -> SSet.union acc entry.def *)
  (*   in *)
  (*   let blocks = block_of_anf scope |> fixpoint_liveness in *)
  (*   let variables = SSet.to_list (get_all_defs SSet.empty blocks) in *)
  (*   (\* let rec helper vars acc block = *\) *)
  (*   (\* in *\) *)
  (*   map *)
  (* ;; *)

  (* let get_map anf : result SMap.t = *)
  (*   let map = SMap.empty in *)
  (*   let rec aux map = function *)

  (*   in *)
  (* aux anf *)

  (* ;; *)
end
