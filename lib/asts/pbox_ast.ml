module PBox = PrintBox

let prog_header_style = PBox.Style.fg_color PBox.Style.Green
let binop_style = PBox.Style.fg_color PBox.Style.Magenta
let expr_keyword_style = PBox.Style.fg_color PBox.Style.Green
let make_binop op = PBox.line_with_style binop_style op
let make_expr e = PBox.line_with_style expr_keyword_style e

let make_type t =
  PBox.line_with_style (PBox.Style.fg_color PBox.Style.Cyan) t
;;

let ident_info id =
  PBox.line_with_style (PBox.Style.fg_color PBox.Style.Red) id
;;

let string_of_type (tp : Tast.tau) : string = Unparser.string_of_type tp

let type_info tp =
  PBox.line_with_style
    (PBox.Style.fg_color PBox.Style.Yellow)
    (string_of_type tp)
;;

let binop_to_node : Tast.binop -> PBox.t = function
  | Plus -> make_binop "Plus"
  | Minus -> make_binop "Minus"
  | Mul -> make_binop "Mul"
  | Div -> make_binop "Div"
  | Rem -> make_binop "Rem"
  | And -> make_binop "And"
  | Or -> make_binop "Or"
  | Eq -> make_binop "Eq"
  | Neq -> make_binop "Neq"
  | Lt -> make_binop "Lt"
  | Le -> make_binop "Le"
  | Gt -> make_binop "Gt"
  | Ge -> make_binop "Ge"
  | Cons -> make_binop "Cons"
;;

let unop_to_node : Tast.unop -> PBox.t = function
  | Neg -> make_binop "Neg"
  | Not -> make_binop "Lnot"
;;

let rec expr_derivation_node (e : Tast.program) =
  match e with
  | Int { int } ->
    PBox.hlist
      ~bars:false
      [ make_expr "IntLit: "; PBox.line (Int64.to_string int) ]
  | Bool { bool } ->
    PBox.hlist
      ~bars:false
      [ make_expr "BoolLit: "; PBox.line (string_of_bool bool) ]
  | Var { id; tp } ->
    PBox.tree
      (make_expr "Lval")
      [ lval_derivation_node id; type_derivation_node tp ]
  | Abs { x; e; tp } ->
    PBox.tree
      (make_expr "Abs")
      [ ident_info x; expr_derivation_node e; type_derivation_node tp ]
  | App { e1; e2; tp } ->
    PBox.tree
      (make_expr "App")
      [ expr_derivation_node e1
      ; expr_derivation_node e2
      ; type_derivation_node tp
      ]
  | Let { id; e1; e2; tp; _ } ->
    PBox.tree
      (make_expr "Let")
      [ ident_info id
      ; expr_derivation_node e1
      ; expr_derivation_node e2
      ; type_derivation_node tp
      ]
  | BinOp { l; op; r; tp } ->
    PBox.tree
      (make_expr "BinOp")
      [ expr_derivation_node l
      ; binop_to_node op
      ; expr_derivation_node r
      ; type_derivation_node tp
      ]
  | UnOp { op; expr; tp } ->
    PBox.tree
      (make_expr "UnOp")
      [ unop_to_node op; expr_derivation_node expr; type_derivation_node tp ]
  | Nil { tp } -> PBox.tree (make_expr "Nil") [ type_derivation_node tp ]

and lval_derivation_node ident =
  PBox.hlist ~bars:false [ make_expr "Var: "; ident_info ident ]

and type_derivation_node tp =
  PBox.hlist ~bars:false [ make_type "Type: "; type_info tp ]
;;

let program_to_tree prog : string =
  PrintBox_text.to_string
    (PBox.tree
       (PBox.line_with_style prog_header_style "Program")
       [ expr_derivation_node prog ])
;;

let program_to_tree_testing prog : string option =
  match prog with
  | Ok p ->
    Some
      (PrintBox_text.to_string
         (PBox.tree
            (PBox.line_with_style prog_header_style "Program")
            [ expr_derivation_node p ]))
  | _ ->
    Printf.printf "Cannot convert this program to a tree";
    None
;;
