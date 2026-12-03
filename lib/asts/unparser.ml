module Tast = Tast

let string_of_tyvar (tyvar : Tast.tyVar) = tyvar

let rec string_of_type (t : Tast.tau) : string =
  match t with
  | TyCon Int -> "int"
  | TyCon Bool -> "bool"
  | TyVar v -> v
  | TList { tp } -> "[" ^ string_of_type tp ^ "]"
  | TFunc { intp; outtp } ->
    let l =
      match intp with TFunc _ -> paren intp | _ -> string_of_type intp
    in
    l ^ " -> " ^ string_of_type outtp
  | TPair { fst; snd } -> component fst ^ " \u{00D7} " ^ component snd
  | TCon { name; args } ->
    name ^ "(" ^ String.concat " | " (List.map string_of_type args) ^ ")"

and component t =
  match t with TFunc _ | TPair _ -> paren t | _ -> string_of_type t

and paren t = "(" ^ string_of_type t ^ ")"

let string_of_scheme : Tast.typeScheme -> string = function
  | Forall { vars; tp } ->
    "∀" ^ String.concat "," vars ^ "." ^ string_of_type tp
;;

let string_of_binop : Tast.binop -> string = function
  | Plus -> "+"
  | Minus -> "-"
  | Mul -> "*"
  | Div -> "-"
  | Rem -> "%"
  | Or -> "or"
  | And -> "and"
  | Eq -> "=="
  | Neq -> "!="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | Cons -> "::"
;;

let string_of_unop : Tast.unop -> string = function
  | Neg -> "-"
  | Not -> "not "
;;

let rec string_of_pattern ({ pkind = kind; _ } : Ast.pattern) : string =
  match kind with
  | PWild -> "_"
  | PVar id -> id
  | PInt i -> Int64.to_string i
  | PBool b -> string_of_bool b
  | PNil -> "Nil"
  | PCons { hd; tl } -> string_of_pattern hd ^ " :: " ^ string_of_pattern tl
  | PPair { fst; snd } ->
    "((" ^ string_of_pattern fst ^ "," ^ string_of_pattern snd ^ "))"
  | PCon { con; args } ->
    "(" ^ con ^ String.concat " " (List.map string_of_pattern args) ^ ")"
;;

let rec string_of_expr ({ kind = texpr; tp; _ } : Tast.expr) : string =
  match texpr with
  | Int { int } -> Int64.to_string int
  | Bool { bool } -> string_of_bool bool
  | Var id -> id
  | Con { name; _ } -> name
  | Nil -> "Nil"
  | Abs { x = id; e } ->
    "\\" ^ id ^ " : " ^ string_of_type tp ^ " -> " ^ string_of_expr e
  | App { e1; e2 } ->
    "("
    ^ string_of_expr e1
    ^ " "
    ^ string_of_expr e2
    ^ " : "
    ^ string_of_type tp
    ^ ")"
  | Let { id; scheme; e1; e2 } ->
    "("
    ^ "let "
    ^ id
    ^ " : "
    ^ string_of_scheme scheme
    ^ " = "
    ^ string_of_expr e1
    ^ " in "
    ^ string_of_expr e2
    ^ ")"
  | BinOp { l; op; r } ->
    "("
    ^ string_of_expr l
    ^ " "
    ^ string_of_binop op
    ^ " "
    ^ string_of_expr r
    ^ ")"
  | UnOp { op; expr } -> "(" ^ string_of_unop op ^ string_of_expr expr ^ ")"
  | Pair { fst; snd } ->
    "((" ^ string_of_expr fst ^ "," ^ string_of_expr snd ^ "))"
  | If { cond; thn; els } ->
    "("
    ^ "if "
    ^ string_of_expr cond
    ^ " then "
    ^ string_of_expr thn
    ^ " else "
    ^ string_of_expr els
    ^ ")"
  | LetRec { id; scheme; e1; e2 } ->
    "("
    ^ "let rec "
    ^ id
    ^ " : "
    ^ string_of_scheme scheme
    ^ " = "
    ^ string_of_expr e1
    ^ " in "
    ^ string_of_expr e2
    ^ ")"
  | Match { scrut; cases } ->
    "("
    ^ "match "
    ^ string_of_expr scrut
    ^ " with "
    ^ String.concat " | " (List.map string_of_case cases)
    ^ ")"

and string_of_case ({ pat; body } : Tast.case) : string =
  string_of_pattern pat ^ " -> " ^ string_of_expr body
;;
