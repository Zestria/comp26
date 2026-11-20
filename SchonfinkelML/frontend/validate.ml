[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open Common
module StringSet = Set.Make (String)

type error = Recursive_use_without_rec of string

let pp_error ppf = function
  | Recursive_use_without_rec name ->
    Format.fprintf ppf "recursive use of '%s' without 'rec'" name
;;

let builtins =
  StringSet.of_list [ "+"; "-"; "*"; "/"; "<"; ">"; "="; "<="; ">="; "print_int" ]
;;

let ( let* ) = Result.bind

(** [occurs_free name bound e] is true when [name] occurs in [e] outside every
    binder for it in [bound].  The binder set is extended while descending, so
    shadowing by a parameter or by an inner [let] is handled naturally. *)
let rec occurs_free name bound = function
  | Ident x -> String.equal x name && not (StringSet.mem x bound)
  | Const _ -> false
  | App (e1, e2) -> occurs_free name bound e1 || occurs_free name bound e2
  | If (e1, e2, e3) ->
    occurs_free name bound e1 || occurs_free name bound e2 || occurs_free name bound e3
  | Abstr (param, body) -> occurs_free name (StringSet.add param bound) body
  | Let (flag, x, rhs, body) ->
    let bound_rhs =
      match flag with
      | Recursive -> StringSet.add x bound
      | NotRecursive -> bound
    in
    occurs_free name bound_rhs rhs || occurs_free name (StringSet.add x bound) body
  | LetRec (first, rest, body) ->
    let names = List.map fst (first :: rest) in
    let bound' = List.fold_left (fun acc n -> StringSet.add n acc) bound names in
    let rhs_ok =
      List.for_all (fun (_, rhs) -> occurs_free name bound' rhs) (first :: rest)
    in
    rhs_ok || occurs_free name bound' body
;;

let rec check_expr bound = function
  | Ident _ | Const _ -> Ok ()
  | App (e1, e2) ->
    let* () = check_expr bound e1 in
    check_expr bound e2
  | If (e1, e2, e3) ->
    let* () = check_expr bound e1 in
    let* () = check_expr bound e2 in
    check_expr bound e3
  | Abstr (param, body) -> check_expr (StringSet.add param bound) body
   | Let (NotRecursive, x, rhs, body)
    when (not (StringSet.mem x bound)) && occurs_free x bound rhs ->
    Error (Recursive_use_without_rec x)
  | Let (NotRecursive, x, rhs, body) ->
    let* () = check_expr bound rhs in
    check_expr (StringSet.add x bound) body
  | Let (Recursive, x, rhs, body) ->
    let* () = check_expr bound rhs in
    check_expr (StringSet.add x bound) body
  | LetRec (first, rest, body) ->
    let bindings = first :: rest in
    let names = List.map fst bindings in
    let bound' = List.fold_left (fun acc n -> StringSet.add n acc) bound names in
    let* () =
      List.fold_left
        (fun acc (_, rhs) ->
           let* () = acc in
           check_expr bound' rhs)
        (Ok ())
        bindings
    in
    check_expr bound' body
;;

let check ?(globals = []) expr =
  let bound = StringSet.union builtins (StringSet.of_list globals) in
  check_expr bound expr
;;
