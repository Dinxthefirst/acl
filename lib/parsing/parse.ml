let from_lexbuf (lexbuf : Lexing.lexbuf) : Asts.Ast.program =
  Parser.prog Lexer.token lexbuf
;;

let from_string ?(file = "<string>") (src : string) : Asts.Ast.program =
  let lexbuf = Lexing.from_string src in
  Lexing.set_filename lexbuf file;
  from_lexbuf lexbuf
;;
