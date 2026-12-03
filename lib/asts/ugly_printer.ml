let string_of_tycon : Tast.tyCon -> string = function
  | Int -> "Int"
  | Bool -> "Bool"
;;

let rec string_of_tau : Tast.tau -> string = function
  | TyCon tp -> "TyCon ( " ^ string_of_tycon tp ^ " )"
  | TyVar tp -> "TyVar ( " ^ tp ^ " )"
  | TFunc { intp; outtp } ->
    "TFunc { intp = "
    ^ string_of_tau intp
    ^ " ; outtp = "
    ^ string_of_tau outtp
    ^ " }"
  | TList { tp } -> "TList { tp = " ^ string_of_tau tp ^ " }"
  | TPair { fst; snd } ->
    "TFunc { fst = "
    ^ string_of_tau fst
    ^ " ; snd = "
    ^ string_of_tau snd
    ^ " }"
  | TCon { name; args } ->
    "TCon { name = "
    ^ name
    ^ " ; args = "
    ^ "[ "
    ^ String.concat "; " (List.map string_of_tau args)
    ^ " ]"
    ^ " }"
;;

let string_of_typescheme : Tast.typeScheme -> string = function
  | Forall { vars; tp } ->
    "Forall { vars = "
    ^ String.concat "; " vars
    ^ " ; tp = "
    ^ string_of_tau tp
    ^ " }"
;;

let string_of_binop : Tast.binop -> string = function
  | Plus -> "Plus"
  | Minus -> "Minus"
  | Mul -> "Mul"
  | Div -> "Div"
  | Rem -> "Rem"
  | And -> "And"
  | Or -> "Or"
  | Eq -> "Eq"
  | Neq -> "Neq"
  | Lt -> "Lt"
  | Le -> "Le"
  | Gt -> "Gt"
  | Ge -> "Ge"
  | Cons -> "Cons"
;;

let string_of_unop : Tast.unop -> string = function
  | Neg -> "Neg"
  | Not -> "Not"
;;

let string_of_pattern ({ pkind = kind; _ } : Ast.pattern) : string =
  match kind with
  | PWild -> "PWild"
  | PVar id -> "PVar {id = " ^ id ^ " }"
  | _ -> ""
;;

let rec string_of_expr ({ kind = expr; tp; _ } : Tast.expr) : string =
  match expr with
  | Var id -> "Var { id = " ^ id ^ " ; tp = " ^ string_of_tau tp ^ " }"
  | Int { int } -> "Int { int = " ^ Int64.to_string int ^ " }"
  | Bool { bool } -> "Bool { bool = " ^ string_of_bool bool ^ " }"
  | Con { name; arity } ->
    "Con { name = ^" ^ name ^ "; arity = " ^ string_of_int arity ^ " }"
  | Nil -> "Nil {tp = " ^ string_of_tau tp ^ " }"
  | Abs { x; e } ->
    "Abs { x = "
    ^ x
    ^ " ; e = "
    ^ string_of_expr e
    ^ " ; tp = "
    ^ string_of_tau tp
    ^ " }"
  | App { e1; e2 } ->
    "App { e1 = "
    ^ string_of_expr e1
    ^ " ; e2 = "
    ^ string_of_expr e2
    ^ " ; tp = "
    ^ string_of_tau tp
    ^ " }"
  | Let { id; scheme; e1; e2 } ->
    "Let { id = "
    ^ id
    ^ " ; scheme = "
    ^ string_of_typescheme scheme
    ^ " ; e1 = "
    ^ string_of_expr e1
    ^ " ; e2 = "
    ^ string_of_expr e2
    ^ " ; tp = "
    ^ string_of_tau tp
    ^ " }"
  | BinOp { l; op; r } ->
    "BinOp { l = "
    ^ string_of_expr l
    ^ " ; op = "
    ^ string_of_binop op
    ^ " ; r = "
    ^ string_of_expr r
    ^ " ; tp = "
    ^ string_of_tau tp
    ^ " }"
  | UnOp { op; expr } ->
    "UnOp { op = "
    ^ string_of_unop op
    ^ " ; expr = "
    ^ string_of_expr expr
    ^ " ; tp = "
    ^ string_of_tau tp
    ^ " }"
  | Pair { fst; snd } ->
    "Pair { fst = "
    ^ string_of_expr fst
    ^ "; snd = "
    ^ string_of_expr snd
    ^ " }"
  | If { cond; thn; els } ->
    "If {cond = "
    ^ string_of_expr cond
    ^ "; thn = "
    ^ string_of_expr thn
    ^ "; els = "
    ^ string_of_expr els
    ^ "}"
  | LetRec { id; scheme; e1; e2 } ->
    "LetRec { id = "
    ^ id
    ^ " ; scheme = "
    ^ string_of_typescheme scheme
    ^ " ; e1 = "
    ^ string_of_expr e1
    ^ " ; e2 = "
    ^ string_of_expr e2
    ^ " ; tp = "
    ^ string_of_tau tp
    ^ " }"
  | Match { scrut; cases } ->
    "Match { scrut = "
    ^ string_of_expr scrut
    ^ " ; cases = "
    ^ "[ "
    ^ String.concat " ; " (List.map string_of_case cases)
    ^ " ]"
    ^ " }"

and string_of_case { pat; body } =
  "Case { pat = "
  ^ string_of_pattern pat
  ^ " ; body = "
  ^ string_of_expr body
  ^ " }"
;;

let string_of_program : Tast.program -> string = string_of_expr
