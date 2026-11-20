[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open SchonfinkelML_frontend.Common
module StringSet = Names.StringSet

let builtins = StringSet.of_list [ "+"; "-"; "*"; "/"; "<"; ">"; "="; "<="; ">=" ]

let rec collect_abstr = function
  | Abstr (x, body) ->
    let params, inner = collect_abstr body in
    x :: params, inner
  | e -> [], e
;;

let build_abstr params body = List.fold_right (fun p acc -> Abstr (p, acc)) params body
let apply_names f names = List.fold_left (fun acc n -> App (acc, Ident n)) f names

type ctx =
  { globals : StringSet.t
  ; subst : (string * expr) list
  }

let rec fv ctx = function
  | Ident x ->
    (match List.assoc_opt x ctx.subst with
     | Some r -> fv { ctx with subst = [] } r
     | None ->
       if StringSet.mem x ctx.globals then StringSet.empty else StringSet.singleton x)
  | Const _ -> StringSet.empty
  | App (a, b) -> StringSet.union (fv ctx a) (fv ctx b)
  | If (c, t, e) -> StringSet.union (fv ctx c) (StringSet.union (fv ctx t) (fv ctx e))
  | Abstr (x, body) -> StringSet.remove x (fv ctx body)
  | LetRec (first, rest, body) ->
    (* The whole group is bound at once: its names are free neither in the
       right-hand sides nor in the body. *)
    let bindings = first :: rest in
    let bound = StringSet.of_list (List.map fst bindings) in
    let in_rhs =
      List.fold_left
        (fun acc (_, e) -> StringSet.union acc (fv ctx e))
        StringSet.empty
        bindings
    in
    StringSet.diff (StringSet.union in_rhs (fv ctx body)) bound
  | Let (NotRecursive, x, e1, e2) ->
    StringSet.union (fv ctx e1) (StringSet.remove x (fv ctx e2))
  | Let (Recursive, x, e1, e2) ->
    StringSet.remove x (StringSet.union (fv ctx e1) (fv ctx e2))
;;

type uniq_state =
  { naming : Names.naming
  ; seen : StringSet.t
  }

let bind_fresh st x =
  if StringSet.mem x st.seen
  then (
    let x', naming = Names.gensym st.naming ~prefix:(x ^ "_") () in
    x', { naming; seen = StringSet.add x' st.seen })
  else x, { st with seen = StringSet.add x st.seen }
;;

let rename env x =
  match List.assoc_opt x env with
  | Some x' -> x'
  | None -> x
;;

let rec uniquify st env = function
  | Ident x -> st, Ident (rename env x)
  | Const _ as e -> st, e
  | App (a, b) ->
    let st, a = uniquify st env a in
    let st, b = uniquify st env b in
    st, App (a, b)
  | If (c, t, e) ->
    let st, c = uniquify st env c in
    let st, t = uniquify st env t in
    let st, e = uniquify st env e in
    st, If (c, t, e)
  | Abstr (x, body) ->
    let x', st = bind_fresh st x in
    let st, body = uniquify st ((x, x') :: env) body in
    st, Abstr (x', body)
  | LetRec ((x, rhs), others, body) ->
    (* Every name of the group is renamed before any right-hand side is
       visited, so all of them see the whole group. *)
    let x', st = bind_fresh st x in
    let st, others_named =
      List.fold_left_map
        (fun st (y, e) ->
           let y', st = bind_fresh st y in
           st, (y, y', e))
        st
        others
    in
    let env' =
      (x, x') :: List.fold_right (fun (y, y', _) acc -> (y, y') :: acc) others_named env
    in
    let st, rhs' = uniquify st env' rhs in
    let st, others' =
      List.fold_left_map
        (fun st (_, y', e) ->
           let st, e' = uniquify st env' e in
           st, (y', e'))
        st
        others_named
    in
    let st, body = uniquify st env' body in
    st, LetRec ((x', rhs'), others', body)
  | Let (flag, x, e1, e2) ->
    let x', st = bind_fresh st x in
    let env_rhs = if flag = Recursive then (x, x') :: env else env in
    let st, e1 = uniquify st env_rhs e1 in
    let st, e2 = uniquify st ((x, x') :: env) e2 in
    st, Let (flag, x', e1, e2)
;;

let rec convert ctx naming = function
  | Ident x as e ->
    (match List.assoc_opt x ctx.subst with
     | Some r -> naming, r
     | None -> naming, e)
  | Const _ as e -> naming, e
  | App (a, b) ->
    let naming, a = convert ctx naming a in
    let naming, b = convert ctx naming b in
    naming, App (a, b)
  | If (c, t, e) ->
    let naming, c = convert ctx naming c in
    let naming, t = convert ctx naming t in
    let naming, e = convert ctx naming e in
    naming, If (c, t, e)
  | Abstr _ as e ->
    let params, body = collect_abstr e in
    let naming, body = convert ctx naming body in
    let fvs =
      StringSet.diff (fv { ctx with subst = [] } body) (StringSet.of_list params)
      |> StringSet.elements
    in
    (match fvs with
     | [] -> naming, build_abstr params body
     | _ :: _ ->
       let clo, naming = Names.gensym naming ~prefix:"clo_" () in
       let extended = build_abstr (fvs @ params) body in
       let wrapper = apply_names (Ident clo) fvs in
       naming, Let (NotRecursive, clo, extended, wrapper))
  | Let (NotRecursive, x, e1, e2) ->
    let params, _ = collect_abstr e1 in
    let known_function = params <> [] && StringSet.is_empty (fv ctx e1) in
    let naming, e1 = convert ctx naming e1 in
    let rest_ctx =
      if known_function then { ctx with globals = StringSet.add x ctx.globals } else ctx
    in
    let naming, e2 = convert rest_ctx naming e2 in
    naming, Let (NotRecursive, x, e1, e2)
  | Let (Recursive, f, rhs, rest) ->
    (match collect_abstr rhs with
     | [], _ ->
       let naming, rhs = convert ctx naming rhs in
       let naming, rest = convert ctx naming rest in
       naming, Let (Recursive, f, rhs, rest)
     | params, body ->
       let fvs = StringSet.elements (StringSet.remove f (fv ctx rhs)) in
       let self = apply_names (Ident f) fvs in
       let naming, body =
         convert { ctx with subst = (f, self) :: ctx.subst } naming body
       in
       let closed = build_abstr (fvs @ params) body in
       (match fvs with
        | [] ->
          let rest_ctx = { ctx with globals = StringSet.add f ctx.globals } in
          let naming, rest = convert rest_ctx naming rest in
          naming, Let (Recursive, f, closed, rest)
        | _ :: _ ->
          let clo, naming = Names.gensym naming ~prefix:"clo_" () in
          let ctx_rest = { ctx with subst = (f, Ident clo) :: ctx.subst } in
          let naming, rest = convert ctx_rest naming rest in
          naming, Let (Recursive, f, closed, Let (NotRecursive, clo, self, rest))))
  | LetRec ((f, rhs), others, body) ->
    let bindings = (f, rhs) :: others in
    let group = List.map fst bindings in
    (* One environment for the whole group: its members call each other, so
       every closure has to carry the same captures in the same order. *)
    let captures =
      List.fold_left
        (fun acc (_, e) -> StringSet.union acc (fv ctx e))
        StringSet.empty
        bindings
      |> fun free -> StringSet.diff free (StringSet.of_list group) |> StringSet.elements
    in
    let self name = apply_names (Ident name) captures in
    (* Without captures the members stay ordinary functions and are known
       inside their own bodies.  With captures every use of a member becomes
       its partial application to the shared environment. *)
    let body_ctx =
      match captures with
      | [] -> { ctx with globals = StringSet.union (StringSet.of_list group) ctx.globals }
      | _ :: _ ->
        { ctx with subst = List.map (fun name -> name, self name) group @ ctx.subst }
    in
    let close_member naming (name, e) =
      let params, inner = collect_abstr e in
      (* A value would turn into a function of the captures, so OCaml itself
         only allows functions on the right of [let rec]. *)
      if captures <> [] && params = []
      then
        invalid_arg
          "closure_convert: 'let rec' with free variables needs a function in every \
           binding";
      let naming, inner = convert body_ctx naming inner in
      naming, (name, build_abstr (captures @ params) inner)
    in
    let naming, first_closed = close_member naming (f, rhs) in
    let naming, rest_closed = List.fold_left_map close_member naming others in
    (match captures with
     | [] ->
       let naming, body = convert body_ctx naming body in
       naming, LetRec (first_closed, rest_closed, body)
     | _ :: _ ->
       let naming, closures =
         List.fold_left_map
           (fun naming name ->
              let clo, naming = Names.gensym naming ~prefix:"clo_" () in
              naming, (name, clo))
           naming
           group
       in
       let rest_ctx =
         { ctx with
           subst = List.map (fun (name, clo) -> name, Ident clo) closures @ ctx.subst
         }
       in
       let naming, body = convert rest_ctx naming body in
       let rest =
         List.fold_right
           (fun (name, clo) acc -> Let (NotRecursive, clo, self name, acc))
           closures
           body
       in
       naming, LetRec (first_closed, rest_closed, rest))
;;

let closure_convert ?(globals = []) e =
  let globals = StringSet.union builtins (StringSet.of_list globals) in
  let naming = Names.naming_of (Names.idents_of_expr globals e) in
  let st, e = uniquify { naming; seen = globals } [] e in
  let convert_naming = { st.naming with counter = 0 } in
  snd (convert { globals; subst = [] } convert_naming e)
;;

let closure_convert_program ?(globals = []) (p : program) : program =
  let top_names =
    List.concat_map
      (function
        | StrLet (_, name, _) -> [ name ]
        | StrLetRec (first, rest) -> List.map fst (first :: rest)
        | StrEval _ -> [])
      p
  in
  let globals = StringSet.union builtins (StringSet.of_list (globals @ top_names)) in
  let reserved =
    List.fold_left
      (fun acc -> function
         | StrLet (_, _, e) | StrEval e -> Names.idents_of_expr acc e
         | StrLetRec (first, rest) ->
           List.fold_left
             (fun acc (_, e) -> Names.idents_of_expr acc e)
             acc
             (first :: rest))
      globals
      p
  in
  let ctx = { globals; subst = [] } in
  let convert_top naming e =
    let st, e = uniquify { naming; seen = globals } [] e in
    let convert_naming = { st.naming with counter = 0 } in
    convert ctx convert_naming e
  in
  let convert_binding naming (name, e) =
    let naming, e = convert_top naming e in
    naming, (name, e)
  in
  let _, items =
    List.fold_left_map
      (fun naming -> function
         | StrLet (flag, name, e) ->
           let naming, e = convert_top naming e in
           naming, StrLet (flag, name, e)
         | StrLetRec (first, rest) ->
           let naming, first = convert_binding naming first in
           let naming, rest = List.fold_left_map convert_binding naming rest in
           naming, StrLetRec (first, rest)
         | StrEval e ->
           let naming, e = convert_top naming e in
           naming, StrEval e)
      (Names.naming_of reserved)
      p
  in
  items
;;

let free_vars ?(globals = []) e =
  let globals = StringSet.union builtins (StringSet.of_list globals) in
  StringSet.elements (fv { globals; subst = [] } e)
;;
