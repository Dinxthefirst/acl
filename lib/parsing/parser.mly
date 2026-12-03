%{
  open Asts.Ast
  module Pos = Asts.Position

  let mk loc kind = { kind; loc = Pos.make_pos loc }
  let abs loc xs e = List.fold_right (fun x e -> mk loc (Abs {x; e})) xs e
%}


%token EOF

%token <int64> INT_LIT
%token <string> IDENT
%token <bool> BOOL_LIT

%token PLUS MINUS MUL DIV REM
%token NOT OR AND 
%token EQ NEQ LT LE GT GE

%token SEQ ";"
%token COMMA ","

%token LPAREN "(" RPAREN ")"

%token LAMBDA "\\" ARROW "->"

%token LET IN
%token REC

%token IF THEN ELSE

%token CONS "::"
%token LBRACKET "["
%token RBRACKET "]"


%start <program> prog
%type <expr> app atomic expr 

%nonassoc LET
%nonassoc ELSE
%right ARROW
%left OR
%left AND
%nonassoc EQ NEQ LT LE GT GE
%right CONS
%left PLUS MINUS
%left MUL DIV REM
%right UNOP


%%

%inline binop:
| PLUS {Plus}
| MINUS {Minus}
| MUL {Mul}
| DIV {Div}
| REM {Rem}
| NEQ {Neq} 
| EQ {Eq}
| LT {Lt}
| LE {Le}
| GT {Gt}
| GE {Ge}
| OR {Or}
| AND {And}

%inline unop:
| MINUS {Neg}
| NOT {Not}


atomic:
| "(" e = expr ")" {e}
| i = INT_LIT {mk $loc (Int {int = i})}
| b = BOOL_LIT {mk $loc (Bool {bool = b})}
| id = IDENT {mk $loc (Var id)}
| "(" e1 = expr "," e2 = expr ")" {mk $loc (Pair {fst = e1; snd = e2})}
| "[" es = separated_list(";", expr) "]"
    {List.fold_right (fun l r -> mk $loc (BinOp {l; op = Cons; r})) es (mk $loc Nil)}

app:
| e1 = app e2 = atomic {mk $loc (App {e1; e2})}
| atomic {$1}

expr:
| "\\" xs = nonempty_list(IDENT) "->" e = expr {abs $loc xs e}
| LET id = IDENT vs = list(IDENT) EQ e1 = expr IN e2 = expr %prec LET
    {mk $loc (Let {id; e1 = abs $loc vs e1; e2})}
| LET REC id = IDENT vs = list(IDENT) EQ e1 = expr IN e2 = expr %prec LET
    {mk $loc (LetRec {id; e1 = abs $loc vs e1; e2})}
| IF c = expr THEN t = expr ELSE e = expr {mk $loc (If {cond = c; thn = t; els = e})}
| l = expr "::" r = expr {mk $loc (BinOp {l; op = Cons; r})}
| l = expr op = binop r = expr {mk $loc (BinOp {l; op; r})}
| op = unop expr = expr %prec UNOP {mk $loc (UnOp {op; expr})}
| app {$1}

prog:
| e = expr EOF {e}
