[@@@ocaml.text "/*"]

(** Copyright 2023-2025, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

let llvm_demo () =
  let context = Llvm.global_context () in
  let builder = Llvm.builder context in
  let () = assert (Llvm_executionengine.initialize ()) in
  let the_module = Llvm.create_module context "main" in
  Llvm.set_target_triple "x86_64-pc-linux-gnu" the_module;
  let _the_execution_engine = Llvm_executionengine.create the_module in
  let module LL = (val LL.make context builder the_module) in
  let i64_type = Llvm.i64_type context in
  let void_type = Llvm.void_type context in
  let ptr_type = Llvm.pointer_type context in
  let prepare_main () =
    let ( let* ) = Result.bind in
    let* print_int = LL.lookup_func "print_int" in
    let ft =
      (* TODO main has special args *)
      let args = Array.make 0 ptr_type in
      Llvm.function_type i64_type args
    in
    let the_function = Llvm.declare_function "main" ft the_module in
    (* Create a new basic block to start insertion into. *)
    let bb = Llvm.append_block context "entry" the_function in
    Llvm.position_at_end bb builder;
    (* Add all arguments to the symbol table and create their allocas. *)
    (* Finish off the function. *)
    let (_ : Llvm.llvalue) =
      LL.build_call
        (Llvm.function_type void_type [| i64_type |])
        print_int
        [ Llvm.const_int i64_type 70 ]
    in
    let (_ : Llvm.llvalue) = Llvm.build_ret (Llvm.const_int i64_type 0) builder in
    (* Validate the generated code, checking for consistency. *)
    if Llvm_analysis.verify_function the_function
    then Ok ()
    else Error ("invalid function generated\n" ^ Llvm.string_of_llvalue the_function)
    (* Optimize the function. *)
    (* let (_ : bool) = Llvm.PassManager.run_function the_function the_fpm in *)
    (* Llvm.dump_value the_function; *)
  in
  let _ =
    Llvm.declare_function
      "print_int"
      (Llvm.function_type (Llvm.void_type context) [| i64_type |])
      the_module
  in
  match prepare_main () with
  | Ok () -> Llvm.print_module "out.ll" the_module
  | Error message ->
    prerr_endline message;
    exit 1
;;

module Cli_options = struct
  type parser =
    | Topdown
    | Menhir

  type stage =
    | Parsing
    | Anf
    | Riscv

  type t =
    { parser : parser
    ; glued_keywords : bool
    ; stop_after : stage
    ; output : string
    }

  type action =
    | Help
    | Compile of t * string

  let usage () =
    print_endline
      "Usage: compiler [--stop-after parsing|anf|riscv] [-o file|-] [-parsing topdown|menhir] \
       [--glued-keywords] input.ml";
    print_endline
      "  --stop-after parsing|anf|riscv  Stop after the selected stage (default: riscv)";
    print_endline
      "  -o file|-                 Write the result to file or stdout (default: stdout)";
    print_endline "  -parsing topdown|menhir  Select parser (default: topdown)";
    print_endline "  --glued-keywords        Allow keywords inside words (topdown only)";
    print_endline "  -h, --help           Show this help"
  ;;

  let read args =
    let finish options input =
      match options.parser, options.glued_keywords, input with
      | Menhir, true, _ -> Error "--glued-keywords requires -parsing topdown"
      | _, _, None -> Error "missing input file"
      | _, _, Some file -> Ok (Compile (options, file))
    in
    let rec scan options input flags = function
      | [] -> finish options input
      | ("--help" | "-h") :: _ when flags -> Ok Help
      | "--" :: rest when flags -> scan options input false rest
      | "--stop-after" :: stage :: rest when flags ->
        (match stage with
         | "parsing" -> scan { options with stop_after = Parsing } input flags rest
         | "anf" -> scan { options with stop_after = Anf } input flags rest
         | "riscv" -> scan { options with stop_after = Riscv } input flags rest
         | _ -> Error ("unknown stage: " ^ stage ^ " (expected parsing, anf or riscv)"))
      | [ "--stop-after" ] when flags -> Error "missing value for --stop-after"
      | "-o" :: output :: rest
        when flags && (output = "-" || not (String.starts_with ~prefix:"-" output)) ->
        scan { options with output } input flags rest
      | "-o" :: _ when flags -> Error "missing value for -o"
      | "-parsing" :: name :: rest when flags ->
        (match name with
         | "topdown" -> scan { options with parser = Topdown } input flags rest
         | "menhir" -> scan { options with parser = Menhir } input flags rest
         | _ -> Error ("unknown parser: " ^ name ^ " (expected topdown or menhir)"))
      | [ "-parsing" ] when flags -> Error "missing value for -parsing"
      | "--glued-keywords" :: rest when flags ->
        scan { options with glued_keywords = true } input flags rest
      | arg :: _ when flags && arg <> "-" && String.starts_with ~prefix:"-" arg ->
        Error ("unknown option: " ^ arg)
      | file :: rest ->
        (match input with
         | None -> scan options (Some file) flags rest
         | Some _ -> Error "expected one input file")
    in
    scan
      { parser = Topdown; glued_keywords = false; stop_after = Riscv; output = "-" }
      None
      true
      args
  ;;
end

module Anf_output = struct
  open MLate_middleend.Anf_ast

  let rec_prefix = function
    | Ast.Rec -> "rec "
    | Ast.Nonrec -> ""
  ;;

  let operator = function
    | Ast.Plus -> "+"
    | Ast.Minus -> "-"
    | Ast.Times -> "*"
    | Ast.Lt -> "<"
  ;;

  let atom out = function
    | IInt n when n < 0 -> Format.fprintf out "(%d)" n
    | IInt n -> Format.pp_print_int out n
    | IVar name -> Format.pp_print_string out name
  ;;

  let rec computation out = function
    | CImm value -> atom out value
    | CBinop (op, left, right) ->
      Format.fprintf out "%a %s %a" atom left (operator op) atom right
    | CApp (fn, arg) -> Format.fprintf out "%a %a" atom fn atom arg
    | CFun (arg, body_expr) ->
      Format.fprintf out "@[<hov 2>fun %s ->@ %a@]" arg body body_expr
    | CIf (cond, yes, no) ->
      Format.fprintf out "@[<hov 2>if %a then@ %a@ else@ %a@]" atom cond body yes body no

  and body out = function
    | ACExpr value -> computation out value
    | ALet (flag, name, value, rest) ->
      Format.fprintf
        out
        "let %s%s = %a in@ %a"
        (rec_prefix flag)
        name
        computation
        value
        body
        rest
  ;;

  let program out bindings =
    List.iter
      (fun { flag; name; body = expr } ->
         Format.fprintf out "@[<hov 2>let %s%s =@ %a@]@." (rec_prefix flag) name body expr)
      bindings
  ;;
end

let stage_output (stage : Cli_options.stage) program =
  match stage with
  | Parsing -> Ok (Printf.sprintf "Parsed %d top-level bindings\n" (List.length program))
  | Anf ->
    Result.map (Format.asprintf "%a" Anf_output.program) (MLate_middleend.Anf.run program)
  | Riscv ->
    let open MLate_middleend in
    let ( let* ) = Result.bind in
    let* anf = Anf.run program in
    let* lifted = Lambda_lifting.run (Closure.run ~globals:[ "print_int" ] anf) in
    MLate_backend.Codegen.generate lifted
;;

let write_output path text =
  let write out =
    Out_channel.output_string out text;
    Out_channel.flush out
  in
  match path with
  | "-" -> write stdout
  | file ->
    let out = Out_channel.open_bin file in
    (match write out with
     | () -> Out_channel.close out
     | exception exn ->
       Out_channel.close_noerr out;
       raise exn)
;;

let report_error status message =
  prerr_endline message;
  exit status
;;

let frontend args =
  match Cli_options.read args with
  | Error message -> report_error 2 message
  | Ok Help -> Cli_options.usage ()
  | Ok (Compile (options, file)) ->
    (try
       let source =
         if file = "-"
         then In_channel.input_all stdin
         else In_channel.with_open_bin file In_channel.input_all
       in
       let parsed =
         match options.parser with
         | Topdown ->
           MLate_frontend.Topdown.parse_with ~glued_keywords:options.glued_keywords source
         | Menhir -> MLate_frontend.Bottomup.parse source
       in
       match parsed with
       | Ok program ->
         (match stage_output options.stop_after program with
          | Ok text -> write_output options.output text
          | Error message -> report_error 1 message)
       | Error (`Parsing_error message) -> report_error 1 message
     with
     | Sys_error message -> report_error 1 message)
;;

let () =
  match Array.to_list Sys.argv with
  | [] | [ _ ] -> llvm_demo ()
  | _ :: args -> frontend args
;;
