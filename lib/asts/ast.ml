module Pos = Position

type ident = string

type binop =
  | Plus
  | Minus
  | Mul
  | Div
  | Rem
  | And
  | Or
  | Eq
  | Neq
  | Lt
  | Le
  | Gt
  | Ge
  | Cons

type unop =
  | Neg
  | Not

type expr =
  { kind : expr_kind
  ; loc : Pos.position
  }

and expr_kind =
  | Var of ident
  | Int of { int : int64 }
  | Bool of { bool : bool }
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
      ; e1 : expr
      ; e2 : expr
      }

type program = expr
