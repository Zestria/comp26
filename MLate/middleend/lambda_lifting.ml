[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

module C = Closure_ast
module L = Lifted_ast

type target =
  { label : C.label
  ; arguments : L.immexpr list
  }

let ( let* ) = Result.bind

let capture_parameters self body =
  let rec collect index parameters = function
    | C.ALet (name, C.CGetCapture (C.IVar closure, slot), body)
      when closure = self && slot = index -> collect (index + 1) (name :: parameters) body
    | body -> List.rev parameters, body
  in
  collect 0 [] body
;;

let known_target known = function
  | L.CPartialApply (label, arguments) -> Some { label; arguments }
  | L.CImm (L.IVar name) -> List.assoc_opt name known
  | _ -> None
;;

let bind_target known name value =
  let target = known_target known value in
  let known = List.remove_assoc name known in
  match target with
  | Some target -> (name, target) :: known
  | None -> known
;;

let atom_uses name = function
  | L.IVar variable -> name = variable
  | L.IInt _ -> false
;;

let rec uses name = function
  | L.ACExpr value -> computation_uses name value
  | L.ALet (bound, value, body) ->
    computation_uses name value || (bound <> name && uses name body)

and computation_uses name = function
  | L.CImm atom -> atom_uses name atom
  | L.CBinop (_, left, right) | L.CApply (left, right) ->
    atom_uses name left || atom_uses name right
  | L.CPartialApply (_, arguments) | L.CCall (_, arguments) ->
    List.exists (atom_uses name) arguments
  | L.CIf (condition, yes, no) ->
    atom_uses name condition || uses name yes || uses name no
;;

let run program =
  let rec expression layouts known functions = function
    | C.ACExpr value ->
      let* value, functions = computation layouts known functions value in
      Ok (L.ACExpr value, functions)
    | C.ALet (name, value, body) ->
      let* value, functions = computation layouts known functions value in
      let* body, functions =
        expression layouts (bind_target known name value) functions body
      in
      Ok (L.ALet (name, value, body), functions)
    | C.ALetCode ({ label; self; parameter; body = code_body }, body) ->
      let parameters, code_body = capture_parameters self code_body in
      let layouts = (label, List.length parameters) :: layouts in
      let arguments = List.map (fun name -> L.IVar name) parameters in
      let recursive = { label; arguments } in
      (* Caller locals are unavailable in lifted code; only self is known here. *)
      let* code_body, functions =
        expression layouts [ self, recursive ] functions code_body
      in
      let code_body =
        if uses self code_body
        then L.ALet (self, L.CPartialApply (label, arguments), code_body)
        else code_body
      in
      let declaration : L.code_decl =
        { label; parameters = parameters @ [ parameter ]; body = code_body }
      in
      expression layouts known (declaration :: functions) body
  and computation layouts known functions = function
    | C.CImm value -> Ok (L.CImm value, functions)
    | C.CBinop (op, left, right) -> Ok (L.CBinop (op, left, right), functions)
    | C.CMakeClosure (label, arguments) ->
      (match List.assoc_opt label layouts with
       | Some count when List.length arguments = count ->
         Ok (L.CPartialApply (label, arguments), functions)
       | Some _ -> Error ("Capture count does not match function: " ^ label)
       | None -> Error ("Unknown code label: " ^ label))
    | C.CGetCapture _ -> Error "Capture loads must form a consecutive function prefix"
    | C.CCallClosure (fn, argument) ->
      let target =
        match fn with
        | C.IVar name -> List.assoc_opt name known
        | C.IInt _ -> None
      in
      let call =
        match target with
        | Some { label; arguments } -> L.CCall (label, arguments @ [ argument ])
        | None -> L.CApply (fn, argument)
      in
      Ok (call, functions)
    | C.CIf (condition, yes, no) ->
      let* yes, functions = expression layouts known functions yes in
      let* no, functions = expression layouts known functions no in
      Ok (L.CIf (condition, yes, no), functions)
  in
  let* functions, bindings, _ =
    List.fold_left
      (fun state ({ name; body } : C.binding) ->
         let* functions, bindings, known = state in
         let* body, functions = expression [] known functions body in
         let known =
           match body with
           | L.ACExpr value -> bind_target known name value
           | _ -> List.remove_assoc name known
         in
         Ok (functions, ({ name; body } : L.binding) :: bindings, known))
      (Ok ([], [], []))
      program
  in
  Ok { L.functions = List.rev functions; bindings = List.rev bindings }
;;
