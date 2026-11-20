%{
  (** Copyright 2023-2025, Kakadu and contributors *)

  (** SPDX-License-Identifier: LGPL-3.0-or-later *)

  open SchonfinkelML_frontend.Common

  let curry params body = List.fold_right elambda params body
%}

%token <string> IDENT
%token <int> INT
%token IF THEN ELSE
%token LET REC AND IN
%token FUN RIGHTARROW
%token UNIT
%token PLUS MINUS TIMES DIV
%token EQ LT GT LE GE
%token LPAREN RPAREN
%token EOF

%start <SchonfinkelML_frontend.Common.program> program

%type <SchonfinkelML_frontend.Common.expr> expr app_expr atom

%nonassoc IN RIGHTARROW
%nonassoc THEN
%nonassoc ELSE
%left EQ LT GT LE GE
%left PLUS MINUS
%left TIMES DIV
%nonassoc UMINUS

%%

program:
  | items = list(structure_item); EOF; { items }
  | e = expr; items = list(structure_item); EOF; { StrEval e :: items }

rec_binding:
  | f = IDENT; ps = list(IDENT); EQ; e = expr;
    { (f, curry ps e) }

rec_bindings:
  | b = rec_binding { [b] }
  | b = rec_binding; AND; bs = rec_bindings { b :: bs }

structure_item:
  | LET; REC; bs = rec_bindings;
    { match bs with
      | [(name, value)] -> StrLet (Recursive, name, value)
      | first :: rest -> StrLetRec (first, rest)
      | [] -> assert false }
  | LET; x = IDENT; ps = list(IDENT); EQ; e = expr;
    { StrLet (NotRecursive, x, curry ps e) }

expr:
  | LET; REC; bs = rec_bindings; IN; e2 = expr;
    { match bs with
      | [(name, value)] -> eletrec name value e2
      | first :: rest -> eletrecs first rest e2
      | [] -> assert false }
  | LET; x = IDENT; ps = list(IDENT); EQ; e1 = expr; IN; e2 = expr;
    { elet x (curry ps e1) e2 }
  | IF; c = expr; THEN; t = expr; { eif c t eunit }
  | IF; c = expr; THEN; t = expr; ELSE; f = expr; { eif c t f }
  | FUN; ps = nonempty_list(IDENT); RIGHTARROW; body = expr; { curry ps body }
  | a = expr; EQ; b = expr; { eeq a b }
  | a = expr; LT; b = expr; { elt a b }
  | a = expr; GT; b = expr; { egt a b }
  | a = expr; LE; b = expr; { elte a b }
  | a = expr; GE; b = expr; { egte a b }
  | a = expr; PLUS; b = expr; { eadd a b }
  | a = expr; MINUS; b = expr; { esub a b }
  | a = expr; TIMES; b = expr; { emul a b }
  | a = expr; DIV; b = expr; { ediv a b }
  | MINUS; e = expr; %prec UMINUS { euminus e }
  | e = app_expr; { e }

app_expr:
  | f = app_expr; a = atom; { eapp f a }
  | e = atom; { e }

atom:
  | x = IDENT; { Ident x }
  | n = INT; { econsti n }
  | UNIT; { eunit }
  | LPAREN; RPAREN; { eunit }
  | LPAREN; e = expr; RPAREN; { e }
