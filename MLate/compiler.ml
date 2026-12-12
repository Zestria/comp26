[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "*/"]

open MLate_frontend
open MLate_middleend
open MLate_backend

(* ---------- Printers ---------- *)

let string_of_ast program =
  let buf = Buffer.create 1024 in
  let rec pp_binop = function
    | Ast.Plus -> "+"
    | Ast.Minus -> "-"
    | Ast.Times -> "*"
    | Ast.Lt -> "<"
  in
  let rec pp_expr prec = function
    | Ast.Int n -> Buffer.add_string buf (string_of_int n)
    | Ast.Var name -> Buffer.add_string buf name
    | Ast.Fun (arg, body) ->
      Buffer.add_string buf ("fun " ^ arg ^ " -> ");
      pp_expr 0 body
    | Ast.App (fn_, arg) ->
      if prec > 0 then Buffer.add_char buf '(';
      pp_expr 1 fn_;
      Buffer.add_char buf ' ';
      pp_expr 2 arg;
      if prec > 0 then Buffer.add_char buf ')'
    | Ast.Binop (op, left, right) ->
      let op_prec =
        match op with
        | Ast.Plus | Ast.Minus -> 1
        | Ast.Times -> 2
        | Ast.Lt -> 0
      in
      if prec > op_prec then Buffer.add_char buf '(';
      pp_expr (op_prec + 1) left;
      Buffer.add_string buf (" " ^ pp_binop op ^ " ");
      pp_expr (op_prec + 1) right;
      if prec > op_prec then Buffer.add_char buf ')'
    | Ast.If (cond, then_, else_) ->
      Buffer.add_string buf "if ";
      pp_expr 0 cond;
      Buffer.add_string buf " then ";
      pp_expr 0 then_;
      Buffer.add_string buf " else ";
      pp_expr 0 else_
    | Ast.Let (binding, body) ->
      Buffer.add_string buf "let ";
      if binding.flag = Ast.Rec then Buffer.add_string buf "rec ";
      Buffer.add_string buf (binding.name ^ " = ");
      pp_expr 0 binding.value;
      Buffer.add_string buf " in ";
      pp_expr 0 body
  in
  let rec pp_binding (b : Ast.binding) =
    Buffer.add_string buf "let ";
    if b.flag = Ast.Rec then Buffer.add_string buf "rec ";
    Buffer.add_string buf (b.name ^ " = ");
    pp_expr 0 b.value
  in
  List.iter
    (fun b ->
       pp_binding b;
       Buffer.add_char buf '\n')
    program;
  Buffer.contents buf
;;

let string_of_anf program =
  let buf = Buffer.create 1024 in
  let rec pp_binop = function
    | Ast.Plus -> "+"
    | Ast.Minus -> "-"
    | Ast.Times -> "*"
    | Ast.Lt -> "<"
  in
  let rec pp_immexpr = function
    | Anf_ast.IInt n -> Buffer.add_string buf (string_of_int n)
    | Anf_ast.IVar name -> Buffer.add_string buf name
  in
  let rec pp_cexpr = function
    | Anf_ast.CImm imm -> pp_immexpr imm
    | Anf_ast.CBinop (op, l, r) ->
      Buffer.add_string buf ("(" ^ pp_binop op ^ " ");
      pp_immexpr l;
      Buffer.add_char buf ' ';
      pp_immexpr r;
      Buffer.add_char buf ')'
    | Anf_ast.CApp (f, x) ->
      Buffer.add_char buf '(';
      pp_immexpr f;
      Buffer.add_char buf ' ';
      pp_immexpr x;
      Buffer.add_char buf ')'
    | Anf_ast.CFun (name, body) ->
      Buffer.add_string buf ("(fun " ^ name ^ " -> ");
      pp_aexpr body;
      Buffer.add_char buf ')'
    | Anf_ast.CIf (c, t, e) ->
      Buffer.add_string buf "(if ";
      pp_immexpr c;
      Buffer.add_string buf " then ";
      pp_aexpr t;
      Buffer.add_string buf " else ";
      pp_aexpr e;
      Buffer.add_char buf ')'
  and pp_aexpr = function
    | Anf_ast.ACExpr c -> pp_cexpr c
    | Anf_ast.ALet (flag, name, rhs, body) ->
      Buffer.add_string buf "(let ";
      if flag = Ast.Rec then Buffer.add_string buf "rec ";
      Buffer.add_string buf (name ^ " = ");
      pp_cexpr rhs;
      Buffer.add_string buf " in ";
      pp_aexpr body;
      Buffer.add_char buf ')'
  in
  let rec pp_binding (b : Anf_ast.binding) =
    Buffer.add_string buf "(let ";
    if b.flag = Ast.Rec then Buffer.add_string buf "rec ";
    Buffer.add_string buf (b.name ^ " = ");
    pp_aexpr b.body;
    Buffer.add_char buf ')';
    Buffer.add_char buf '\n'
  in
  List.iter pp_binding program;
  Buffer.contents buf
;;

(* ---------- CLI ---------- *)

module Cli = struct
  type parser =
    | Topdown
    | Menhir

  type stop_after =
    | Parsing
    | Anf
    | Riscv

  type t =
    { parser : parser
    ; glued_keywords : bool
    ; stop_after : stop_after
    ; check_heap : bool
    ; output : string option
    ; input : string option
    }

  let default =
    { parser = Topdown
    ; glued_keywords = false
    ; stop_after = Riscv
    ; check_heap = false
    ; output = None
    ; input = None
    }
  ;;

  let usage () =
    print_endline "Usage: compiler [options] input.ml";
    print_endline "  -parsing topdown|menhir  Select parser (default: topdown)";
    print_endline "  --glued-keywords        Allow keywords inside words (topdown only)";
    print_endline "  --stop-after parsing|anf|riscv  Stop after stage (default: riscv)";
    print_endline "  --check-heap            Emit heap limit checks";
    print_endline "  -o FILE                 Output file (- for stdout, default: stdout)";
    print_endline "  -h, --help              Show this help"
  ;;

  let read args =
    let rec scan acc = function
      | [] ->
        (match acc.parser, acc.glued_keywords, acc.input with
         | Menhir, true, _ -> Error "--glued-keywords requires -parsing topdown"
         | _, _, None -> Error "missing input file"
         | _, _, Some _ -> Ok acc)
      | "--help" :: _ | "-h" :: _ -> Ok { acc with input = Some "help" }
      | "--" :: rest ->
        (match rest with
         | file :: rest -> scan { acc with input = Some file } rest
         | [] -> Error "missing input file")
      | "-parsing" :: name :: rest ->
        (match name with
         | "topdown" -> scan { acc with parser = Topdown } rest
         | "menhir" -> scan { acc with parser = Menhir } rest
         | _ -> Error ("unknown parser: " ^ name ^ " (expected topdown or menhir)"))
      | [ "-parsing" ] -> Error "missing value for -parsing"
      | "--glued-keywords" :: rest -> scan { acc with glued_keywords = true } rest
      | "--stop-after" :: stage :: rest ->
        (match stage with
         | "parsing" -> scan { acc with stop_after = Parsing } rest
         | "anf" -> scan { acc with stop_after = Anf } rest
         | "riscv" -> scan { acc with stop_after = Riscv } rest
         | _ -> Error ("unknown stage: " ^ stage ^ " (expected parsing, anf, or riscv)"))
      | [ "--stop-after" ] -> Error "missing value for --stop-after"
      | "--check-heap" :: rest -> scan { acc with check_heap = true } rest
      | "-o" :: file :: rest -> scan { acc with output = Some file } rest
      | [ "-o" ] -> Error "missing value for -o"
      | "-" :: rest -> scan { acc with input = Some "-" } rest
      | arg :: _ when String.starts_with ~prefix:"-" arg ->
        Error ("unknown option: " ^ arg)
      | file :: rest ->
        (match acc.input with
         | None -> scan { acc with input = Some file } rest
         | Some _ -> Error "expected one input file")
    in
    scan default args
  ;;

  let execute opts =
    match opts.input with
    | Some "help" ->
      usage ();
      exit 0
    | None -> Error "missing input file"
    | Some file ->
      let source =
        if file = "-"
        then In_channel.input_all stdin
        else In_channel.with_open_bin file In_channel.input_all
      in
      let parse source =
        match opts.parser with
        | Topdown -> Topdown.parse_with ~glued_keywords:opts.glued_keywords source
        | Menhir -> Bottomup.parse source
      in
      let parsed = parse source in
      (match parsed with
       | Error (`Parsing_error msg) -> Error msg
       | Ok ast ->
         if opts.stop_after = Parsing
         then Ok (string_of_ast ast)
         else (
           match Anf.run ast with
           | Error msg -> Error msg
           | Ok anf ->
             if opts.stop_after = Anf
             then Ok (string_of_anf anf)
             else (
               let closure = Closure.run ~globals:[ "print_int" ] anf in
               match Lambda_lifting.run closure with
               | Error msg -> Error msg
               | Ok lifted ->
                 let asm =
                   Codegen.generate ~check_heap:opts.check_heap lifted
                 in
                 (match asm with
                  | Error msg -> Error msg
                  | Ok asm -> Ok asm))))
  ;;
end

(* ---------- Main ---------- *)

let () =
  match Array.to_list Sys.argv with
  | [] | [ _ ] ->
    Cli.usage ();
    exit 0
  | _ :: args ->
    (match Cli.read args with
     | Error msg ->
       prerr_endline msg;
       exit 2
     | Ok opts ->
       (match Cli.execute opts with
        | Error msg ->
          prerr_endline msg;
          exit 1
        | Ok output ->
          let out_ch =
            match opts.output with
            | Some "-" | None -> stdout
            | Some file ->
              (try open_out file with
               | Sys_error msg ->
                 prerr_endline msg;
                 exit 1)
          in
          output_string out_ch output;
          if out_ch <> stdout then close_out out_ch))
;;
