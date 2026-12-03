type ident = Ast.ident

type tyCon =
  | Int
  | Bool

type tyVar = string

type tau =
  | TyCon of tyCon
  | TyVar of tyVar
  | TFunc of
      { intp : tau
      ; outtp : tau
      }
  | TList of { tp : tau }

type typeScheme =
  | Forall of
      { vars : tyVar list
      ; tp : tau
      }

type binop = Ast.binop
type unop = Ast.unop

type expr =
  | Var of
      { id : ident
      ; tp : tau
      }
  | Int of { int : int64 }
  | Bool of { bool : bool }
  | Abs of
      { x : ident
      ; e : expr
      ; tp : tau
      }
  | App of
      { e1 : expr
      ; e2 : expr
      ; tp : tau
      }
  | Let of
      { id : ident
      ; scheme : typeScheme
      ; e1 : expr
      ; e2 : expr
      ; tp : tau
      }
  | BinOp of
      { l : expr
      ; op : binop
      ; r : expr
      ; tp : tau
      }
  | UnOp of
      { op : unop
      ; expr : expr
      ; tp : tau
      }
  | Nil of { tp : tau }

type program = expr
