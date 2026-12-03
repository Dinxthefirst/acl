module Lexer = Parsing.Lexer
module Parser = Parsing.Parser
module Semant = Semant.Robinson
module Tast = Asts.Tast
module Ugly = Asts.Ugly_printer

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
  | Semant.Type_error err ->
    Printf.eprintf "type error: %s\n%!" err;
    exit 30
;;

let tast_of_prog prog = Ugly.string_of_program prog

let () =
  Sys.argv.(1) |> parse |> semant |> tast_of_prog |> Printf.printf "%s\n%!"
;;
