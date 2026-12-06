[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module Ast = MLate_frontend.Ast
module A = Anf_ast
module C = Closure_ast
module Names = Free_vars.Names

(* Reserve bound names as well as free names so generated locals cannot capture
   anything, even when the caller uses a different alpha-renaming scheme. *)
let rec names used = function
  | A.ACExpr value -> computation_names used value
  | A.ALet (_, name, value, body) ->
    names (computation_names (Names.add name used) value) body

and computation_names used = function
  | A.CImm (A.IVar name) -> Names.add name used
  | A.CImm (A.IInt _) -> used
  | A.CBinop (_, left, right) | A.CApp (left, right) ->
    List.fold_left
      (fun used -> function
         | A.IVar name -> Names.add name used
         | A.IInt _ -> used)
      used
      [ left; right ]
  | A.CFun (parameter, body) -> names (Names.add parameter used) body
  | A.CIf (condition, yes, no) ->
    let used =
      match condition with
      | A.IVar name -> Names.add name used
      | A.IInt _ -> used
    in
    names (names used yes) no
;;

let recursive_name flag name = if flag = Ast.Rec then Some name else None

let atom env = function
  | A.IVar name -> C.IVar (Option.value (List.assoc_opt name env) ~default:name)
  | A.IInt n -> C.IInt n
;;

let run ?(globals = []) program =
  let globals = Names.of_list globals in
  let used =
    List.fold_left
      (fun used (binding : A.binding) -> names (Names.add binding.name used) binding.body)
      globals
      program
  in
  let rec fresh next_id =
    let name = Printf.sprintf "cc%d" next_id in
    if Names.mem name used then fresh (next_id + 1) else name, next_id + 1
  in
  let rec expression env recursive next_id = function
    | A.ACExpr value ->
      computation env recursive next_id value (fun value next_id ->
        C.ACExpr value, next_id)
    | A.ALet (flag, name, value, body) ->
      computation env (recursive_name flag name) next_id value (fun value next_id ->
        let body, next_id = expression env None next_id body in
        C.ALet (name, value, body), next_id)
  and computation env recursive next_id value continue =
    match value with
    | A.CImm value -> continue (C.CImm (atom env value)) next_id
    | A.CBinop (op, left, right) ->
      continue (C.CBinop (op, atom env left, atom env right)) next_id
    | A.CApp (fn, argument) ->
      continue (C.CCallClosure (atom env fn, atom env argument)) next_id
    | A.CIf (condition, yes, no) ->
      let yes, next_id = expression env None next_id yes in
      let no, next_id = expression env None next_id no in
      continue (C.CIf (atom env condition, yes, no)) next_id
    | A.CFun (parameter, body) ->
      let captures = Names.remove parameter (Free_vars.expression body) in
      let captures =
        match recursive with
        | None -> captures
        | Some name -> Names.remove name captures
      in
      let captures = Names.elements (Names.diff captures globals) in
      let label, next_id = fresh next_id in
      let self, next_id = fresh next_id in
      let inner_env =
        match recursive with
        | None -> []
        | Some name -> [ name, self ]
      in
      let inner_env, loads, next_id =
        List.fold_left
          (fun (inner_env, loads, next_id) name ->
             let local, next_id = fresh next_id in
             (name, local) :: inner_env, local :: loads, next_id)
          (inner_env, [], next_id)
          captures
      in
      let body, next_id = expression inner_env None next_id body in
      let body =
        List.fold_right
          (fun (index, local) body ->
             C.ALet (local, C.CGetCapture (C.IVar self, index), body))
          (List.mapi (fun index local -> index, local) (List.rev loads))
          body
      in
      let declaration : C.code_decl = { label; self; parameter; body } in
      let closure =
        C.CMakeClosure (label, List.map (fun name -> atom env (A.IVar name)) captures)
      in
      let body, next_id = continue closure next_id in
      C.ALetCode (declaration, body), next_id
  in
  let _, bindings =
    List.fold_left_map
      (fun next_id ({ flag; name; body } : A.binding) ->
         let body, next_id = expression [] (recursive_name flag name) next_id body in
         next_id, ({ name; body } : C.binding))
      0
      program
  in
  bindings
;;
