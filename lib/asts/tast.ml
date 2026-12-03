module Pos = Position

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
  | TPair of
      { fst : tau
      ; snd : tau
      }
  | TCon of
      { name : ident
      ; args : tau list
      }

type typeScheme =
  | Forall of
      { vars : tyVar list
      ; tp : tau
      }

type binop = Ast.binop
type unop = Ast.unop

type expr =
  { kind : expr_kind
  ; tp : tau
  ; loc : Pos.position
  }

and expr_kind =
  | Var of ident
  | Int of { int : int64 }
  | Bool of { bool : bool }
  | Con of
      { name : ident
      ; arity : int
      }
  | Nil
  | Abs of
      { x : ident
      ; e : expr
      }
  | App of
      { e1 : expr
      ; e2 : expr
      }
  | Let of
      { id : ident
      ; scheme : typeScheme
      ; e1 : expr
      ; e2 : expr
      }
  | BinOp of
      { l : expr
      ; op : binop
      ; r : expr
      }
  | UnOp of
      { op : unop
      ; expr : expr
      }
  | Pair of
      { fst : expr
      ; snd : expr
      }
  | If of
      { cond : expr
      ; thn : expr
      ; els : expr
      }
  | LetRec of
      { id : ident
      ; scheme : typeScheme
      ; e1 : expr
      ; e2 : expr
      }
  | Match of
      { scrut : expr
      ; cases : case list
      }

and case =
  { pat : Ast.pattern
  ; body : expr
  }

type program = expr
