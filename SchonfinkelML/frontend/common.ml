[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

type token =
  | IF
  | THEN
  | ELSE
  | LET
  | REC
  | AND
  | IN
  | IDENT of string
  | INT of int
  (* | FLOAT of float *)
  (* | STRING of string *)
  (* | BOOL of bool *)
  | UNIT
  | PLUS
  | MINUS
  | TIMES
  | DIV
  | EQ
  | LT
  | GT
  | LE
  | GE
  | LPAREN
  | RPAREN
  | EOF
  | FUN
  | RIGHTARROW

type literal =
  | LitInt of int
  | LitUnit
(* | LitFloat of float *)
(* | LitString of string *)
(* | LitBool of bool *)

type let_flag =
  | Recursive
  | NotRecursive

type expr =
  | Ident of string
  | Const of literal
  | App of expr * expr
  | Let of let_flag * string * expr * expr
  | LetRec of (string * expr) * (string * expr) list * expr
  | If of expr * expr * expr
  | Abstr of string * expr

type structure_item =
  | StrLet of let_flag * string * expr
  | StrLetRec of (string * expr) * (string * expr) list
  | StrEval of expr

type program = structure_item list

(* Smart constructors, prefer them instead of ordinary ones *)

let eletrec v e1 e2 = Let (Recursive, v, e1, e2)
let eletrecs first rest body = LetRec (first, rest, body)
let elet v e1 e2 = Let (NotRecursive, v, e1, e2)
let econsti i = Const (LitInt i)
let eident i = Ident i
let eunit = Const LitUnit
let eapp e1 e2 = App (e1, e2)
let eif e1 e2 e3 = If (e1, e2, e3)
let elambda v e = Abstr (v, e)
let eadd a b = App (App (Ident "+", a), b)
let esub a b = App (App (Ident "-", a), b)
let emul a b = App (App (Ident "*", a), b)
let ediv a b = App (App (Ident "/", a), b)
let egte a b = App (App (Ident ">=", a), b)
let elte a b = App (App (Ident "<=", a), b)
let elt a b = App (App (Ident "<", a), b)
let egt a b = App (App (Ident ">", a), b)
let eeq a b = App (App (Ident "=", a), b)
let euminus a = App (Ident "-", a)
let rec_bindings (first, rest) = first :: rest

let is_binop = function
  | "+" | "-" | "*" | "/" | "<" | ">" | "=" | "<=" | ">=" -> true
  | _ -> false
;;

let pp_literal ppf = function
  | LitInt i -> Format.fprintf ppf "%d" i
  | LitUnit -> Format.fprintf ppf "()"
;;

(* | LitFloat f -> Format.fprintf ppf "%g" f *)
(* | LitString s -> Format.fprintf ppf "\"%s\"" s *)
(* | LitBool b -> Format.fprintf ppf (if b then "true" else "false") *)

let pp_token ppf = function
  | IF -> Format.fprintf ppf "if"
  | THEN -> Format.fprintf ppf "then"
  | ELSE -> Format.fprintf ppf "else"
  | LET -> Format.fprintf ppf "let"
  | REC -> Format.fprintf ppf "rec"
  | AND -> Format.fprintf ppf "and"
  | IN -> Format.fprintf ppf "in"
  | IDENT s -> Format.fprintf ppf "%s" s
  | INT i -> Format.fprintf ppf "%d" i
  (* | FLOAT f -> Format.fprintf ppf "%g" f *)
  (* | STRING s -> Format.fprintf ppf "\"%s\"" s *)
  (* | BOOL b -> Format.fprintf ppf (if b then "true" else "false") *)
  | UNIT -> Format.fprintf ppf "()"
  | PLUS -> Format.fprintf ppf "+"
  | MINUS -> Format.fprintf ppf "-"
  | TIMES -> Format.fprintf ppf "*"
  | DIV -> Format.fprintf ppf "/"
  | EQ -> Format.fprintf ppf "="
  | LT -> Format.fprintf ppf "<"
  | GT -> Format.fprintf ppf ">"
  | LE -> Format.fprintf ppf "<="
  | GE -> Format.fprintf ppf ">="
  | LPAREN -> Format.fprintf ppf "("
  | RPAREN -> Format.fprintf ppf ")"
  | EOF -> Format.fprintf ppf "EOF"
  | FUN -> Format.fprintf ppf "fun"
  | RIGHTARROW -> Format.fprintf ppf "->"
;;

let rec pp_expr ppf = function
  | Ident x -> Format.fprintf ppf "%s" x
  | Const l -> pp_literal ppf l
  | App (App (Ident op, e1), e2) when is_binop op ->
    Format.fprintf ppf "@[%a %s %a@]" pp_atom_like e1 op pp_atom_like e2
  | App (e1, e2) -> Format.fprintf ppf "@[(%a %a)@]" pp_atom_like e1 pp_atom_like e2
  | Let (Recursive, x, e1, e2) ->
    Format.fprintf ppf "@[<2>let rec %s =@ %a@ in@ %a@]" x pp_expr e1 pp_expr e2
  | Let (NotRecursive, x, e1, e2) ->
    Format.fprintf ppf "@[<2>let %s =@ %a@ in@ %a@]" x pp_expr e1 pp_expr e2
  | LetRec ((name, e1), rest, e2) ->
    Format.fprintf ppf "@[<2>let rec %s =@ %a" name pp_expr e1;
    List.iter (fun (n, e) -> Format.fprintf ppf "@ and %s =@ %a" n pp_expr e) rest;
    Format.fprintf ppf "@ in@ %a@]" pp_expr e2
  | If (e1, e2, e3) ->
    Format.fprintf ppf "@[<2>if %a then@ %a@ else@ %a@]" pp_expr e1 pp_expr e2 pp_expr e3
  | Abstr (v, e) -> Format.fprintf ppf "@[<2>fun %s -> %a@]" v pp_expr e

and pp_atom_like ppf e =
  match e with
  | Abstr _ | If _ | Let _ | LetRec _ -> Format.fprintf ppf "(%a)" pp_expr e
  | App (App (Ident op, _), _) when is_binop op -> Format.fprintf ppf "(%a)" pp_expr e
  | Ident _ | Const _ | App _ -> pp_expr ppf e
;;

let string_of_expr e = Format.asprintf "%a" pp_expr e

let pp_structure_item ppf = function
  | StrLet (Recursive, x, e) -> Format.fprintf ppf "let rec %s = %a" x pp_expr e
  | StrLet (NotRecursive, x, e) -> Format.fprintf ppf "let %s = %a" x pp_expr e
  | StrLetRec ((name, e), rest) ->
    Format.fprintf ppf "let rec %s = %a" name pp_expr e;
    List.iter (fun (n, e) -> Format.fprintf ppf " and %s = %a" n pp_expr e) rest
  | StrEval e -> pp_expr ppf e
;;

let pp_program ppf items =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.fprintf ppf "@\n")
    pp_structure_item
    ppf
    items
;;

let string_of_program p = Format.asprintf "%a" pp_program p
