{
  open Parser
  exception Err of Lexing.position * string

  let error_at p msg = raise (Err (p, msg))
  let error lexbuf msg = error_at (Lexing.lexeme_start_p lexbuf) msg
}

let boolean = "true" | "false"
let digit = ['0'-'9']
let integer = ('0' | ['1'-'9']digit*)
let lower = ['a'-'z']
let upper = ['A'-'Z']
let letter = lower | upper
let id  = (lower | '_') (letter | digit | '_')*
let uid = upper (letter | digit | '_')*
let bad_int = '0' digit+
let bad_num = digit+ (letter | '_') (letter | digit | '_')*

rule token = parse
| eof {EOF}
| [' ' '\t' '\r'] {token lexbuf}
| '\n' | "\r\n" {Lexing.new_line lexbuf; token lexbuf}
| "(*" {comment (Lexing.lexeme_start_p lexbuf) 0 lexbuf}
| "*)" {error lexbuf "Unmatched '*)'."}
| '+'   {PLUS}
| '-'   {MINUS}
| '*'   {MUL}
| '/'   {DIV}
| "mod" {REM}
| "<>" {NEQ}
| "=" {EQ}
| '<' {LT}
| "<=" {LE}
| '>' {GT}
| ">=" {GE}
| "not" {NOT}
| "or" {OR}
| "and" {AND}
| '(' {LPAREN}
| ')' {RPAREN}
| ',' {COMMA}
| "let" {LET}
| "in" {IN}
| "if" {IF}
| "then" {THEN}
| "else" {ELSE}
| "rec" {REC}
(* | "type"  {TYPE} *)
| "match" {MATCH}
| "with"  {WITH}
| "|"     {BAR}
| "_"     {UNDERSCORE}
| uid as i {UIDENT i}
| "\\" {LAMBDA}
| "->" {ARROW}
| "::" {CONS}
| "[" {LBRACKET}
| "]" {RBRACKET}
| ";" {SEQ}
| boolean as b {BOOL_LIT (bool_of_string b)}
| bad_int as i {error lexbuf (Printf.sprintf "Leading zeros not allowed in '%s'." i)}
| bad_num as s {error lexbuf (Printf.sprintf "Invalid number '%s'." s)}
| integer as i {
    match Int64.of_string_opt i with
    | Some n -> INT_LIT n
    | None -> error lexbuf (Printf.sprintf "Integer literal '%s' out of range." i)
  }
| id as i {IDENT i} 
| _ as e {error lexbuf (Printf.sprintf "Unexpected symbol '%c'." e)}
and comment start depth = parse
| "*)" {if depth = 0 then token lexbuf else comment start (depth - 1) lexbuf}
| "(*" {comment start (depth + 1) lexbuf}
| '\n' | "\r\n" {Lexing.new_line lexbuf; comment start depth lexbuf}
| eof {error_at start "Unterminated comment."}
| _ {comment start depth lexbuf}
