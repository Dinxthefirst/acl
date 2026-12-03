module Tast = Tast

let string_of_tyvar (tyvar : Tast.tyVar) = tyvar

let rec string_of_type (tp : Tast.tau) : string =
  match tp with
  | TyCon tyCon -> (match tyCon with Int -> "int" | Bool -> "bool")
  | TyVar tyVar -> string_of_tyvar tyVar
  | TFunc { intp; outtp } ->
    (match intp with
     | TFunc _ -> "(" ^ string_of_type intp ^ ")"
     | _ -> string_of_type intp)
    ^ " -> "
    ^ string_of_type outtp
  | TList { tp } ->
    (match tp with
     | TList _ | TFunc _ -> "(" ^ string_of_type tp ^ ")"
     | _ -> string_of_type tp)
    ^ " list"
  | TPair { fst; snd } ->
    "(" ^ string_of_type fst ^ "," ^ string_of_type snd ^ ")"
;;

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

let rec string_of_expr ({ kind = texpr; tp; _ } : Tast.expr) : string =
  match texpr with
  | Int { int } -> Int64.to_string int
  | Bool { bool } -> string_of_bool bool
  | Var id -> id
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
;;
