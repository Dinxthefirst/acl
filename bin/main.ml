module Lexer = Parsing.Lexer
module Parser = Parsing.Parser
module Semant = Semant.Robinson
module SO = Eval.Semobj
module Tast = Asts.Tast
module Pbox_eval = Eval.Pbox_eval
module Pbox_ast = Asts.Pbox_ast
module Ugly = Asts.Ugly_printer
module Eval = Eval.Evaluator

let init_lexer filename =
  let input = open_in filename in
  let filebuf = Lexing.from_channel input in
  filebuf.lex_curr_p <- { filebuf.lex_curr_p with pos_fname = filename };
  input, filebuf
;;

let error_exit code (p : Lexing.position) msg =
  Printf.eprintf
    "%s:%d:%d: %s\n%!"
    p.pos_fname
    p.pos_lnum
    (p.pos_cnum - p.pos_bol + 1)
    msg;
  exit code
;;

let parse file =
  let input, filebuf =
    try init_lexer file with
    | Sys_error msg ->
      Printf.eprintf "%s\n%!" msg;
      exit 1
  in
  let res =
    try Parser.prog Lexer.token filebuf with
    | Lexer.Err (p, msg) -> error_exit 10 p msg
    | Parser.Error ->
      let tok =
        match Lexing.lexeme filebuf with
        | "" -> "end of file"
        | s -> "'" ^ s ^ "'"
      in
      error_exit 20 filebuf.lex_start_p ("syntax error at " ^ tok)
  in
  close_in input;
  res
;;

let semant prog =
  try Semant.infer_program prog with
  | Semant.Type_error (pos, msg) ->
    error_exit 30 pos.start_pos ("type error: " ^ msg)
;;

let tree_of_SO prog = Pbox_eval.value_to_tree prog

let eval (prog : Tast.program) : SO.value =
  try Eval.eval_program prog with
  | SO.Runtime_error msg ->
    Printf.eprintf "runtime error: %s\n%!" msg;
    exit 40
;;

let tree_of_prog s = Pbox_ast.program_to_tree s
let tast_of_prog prog = Ugly.string_of_program prog

let commands =
  [ ("run", fun tprog -> tprog |> eval |> tree_of_SO)
  ; "sem", tree_of_prog
  ; "ast", tast_of_prog
  ]
;;

let usage () =
  Printf.eprintf
    "usage: %s (%s) FILE\n%!"
    Sys.argv.(0)
    (String.concat "|" (List.map fst commands));
  exit 2
;;

let () =
  match Sys.argv with
  | [| _; cmd; file |] ->
    (match List.assoc_opt cmd commands with
     | Some output -> file |> parse |> semant |> output |> print_endline
     | None -> usage ())
  | _ -> usage ()
;;
