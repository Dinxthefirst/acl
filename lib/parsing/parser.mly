%{
  open Asts.Ast
  module Pos = Asts.Position

  let mk loc kind = { kind; loc = Pos.make_pos loc }
  let abs loc xs e = List.fold_right (fun x e -> mk loc (Abs {x; e})) xs e
  let mkp loc pkind = { pkind; ploc = Pos.make_pos loc }
  let mkt loc tkind = { tkind; tloc = Pos.make_pos loc}
%}


%token EOF

%token <int64> INT_LIT
%token <string> IDENT
%token <string> UIDENT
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

%token MATCH WITH BAR UNDERSCORE TYPE

%token IF THEN ELSE

%token CONS "::"
%token LBRACKET "["
%token RBRACKET "]"


%start <program> prog
%type <expr> app atomic expr 

%nonassoc LET
%nonassoc below_BAR
%nonassoc BAR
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
| c = UIDENT {mk $loc (Con c)}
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
| MATCH scrut = expr WITH option(BAR) cases = cases 
    {mk $loc (Match {scrut; cases})}
| l = expr "::" r = expr {mk $loc (BinOp {l; op = Cons; r})}
| l = expr op = binop r = expr {mk $loc (BinOp {l; op; r})}
| op = unop expr = expr %prec UNOP {mk $loc (UnOp {op; expr})}
| app {$1}

cases:
| c = case %prec below_BAR {[c]}
| c = case BAR cs = cases {c :: cs}

case:
| pat = pattern "->" body = expr {{pat; body}}

pattern:
| hd = pat_app "::" tl = pattern {mkp $loc (PCons {hd; tl})}
| pat_app {$1}

pat_app:
| con = UIDENT args = nonempty_list(pat_atom) {mkp $loc (PCon {con; args})}
| pat_atom {$1}

pat_atom:
| UNDERSCORE {mkp $loc PWild}
| x = IDENT {mkp $loc (PVar x)}
| i = INT_LIT {mkp $loc (PInt i)}
| b = BOOL_LIT {mkp $loc (PBool b)}
| con = UIDENT {mkp $loc (PCon {con; args = []})}
| "[" ps = separated_list(";", pattern) "]"
    {List.fold_right (fun hd tl -> mkp $loc (PCons {hd; tl})) ps (mkp $loc PNil)}
| "(" p1 = pattern "," p2 = pattern ")" {mkp $loc (PPair {fst = p1; snd = p2})}
| "(" p = pattern ")" {p}

ty_app:
| name = IDENT args = nonempty_list(ty_atom) {mkt $loc (TEName {name; args})}
| ty_atom {$1}

ty_prod:
| t1 = ty_app MUL t2 = ty_app {mkt $loc (TEPair (t1, t2))}
| ty_app {$1}

ty:
| t1 = ty_prod "->" t2 = ty {mkt $loc (TEArrow (t1, t2))}
| ty_prod {$1}

ty_atom:
| name = IDENT {mkt $loc (TEName {name; args = []})}
| "[" t = ty "]" {mkt $loc (TEList t)}
| "(" t = ty ")" {t}

ctor_decl:
| cname = UIDENT cargs = list(ty_atom) {{cname; cargs; cloc = Pos.make_pos $loc}}

type_decl:
| TYPE tname = IDENT params = list(IDENT) EQ option(BAR)
  ctors = separated_nonempty_list(BAR, ctor_decl) IN
    {{tname; params; ctors; dloc = Pos.make_pos $loc}}

prog:
| decls = list(type_decl) body = expr EOF {{decls; body}}
