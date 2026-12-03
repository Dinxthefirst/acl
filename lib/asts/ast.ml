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

type pattern =
  { pkind : pattern_kind
  ; ploc : Pos.position
  }

and pattern_kind =
  | PWild
  | PVar of ident
  | PInt of int64
  | PBool of bool
  | PNil
  | PCons of
      { hd : pattern
      ; tl : pattern
      }
  | PPair of
      { fst : pattern
      ; snd : pattern
      }
  | PCon of
      { con : ident
      ; args : pattern list
      }

type expr =
  { kind : expr_kind
  ; loc : Pos.position
  }

and expr_kind =
  | Var of ident
  | Int of { int : int64 }
  | Bool of { bool : bool }
  | Con of ident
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
  | Match of
      { scrut : expr
      ; cases : case list
      }

and case =
  { pat : pattern
  ; body : expr
  }

type ty_expr =
  { tkind : ty_kind
  ; tloc : Pos.position
  }

and ty_kind =
  | TEName of
      { name : ident
      ; args : ty_expr list
      }
  | TEArrow of ty_expr * ty_expr
  | TEPair of ty_expr * ty_expr
  | TEList of ty_expr

type ctor_decl =
  { cname : ident
  ; cargs : ty_expr list
  ; cloc : Pos.position
  }

type type_decl =
  { tname : ident
  ; params : ident list
  ; ctors : ctor_decl list
  ; dloc : Pos.position
  }

type program =
  { decls : type_decl list
  ; body : expr
  }
