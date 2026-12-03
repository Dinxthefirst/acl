module Tast = Asts.Tast
module SO = Semobj
module E = Util.Env

let rec equal (v1 : SO.value) (v2 : SO.value) : bool option =
  match v1, v2 with
  | Int a, Int b -> Some (Int64.equal a b)
  | Bool a, Bool b -> Some (a = b)
  | List { vs = a }, List { vs = b } ->
    if List.compare_lengths a b <> 0
    then Some false
    else
      List.fold_left2
        (fun acc x y -> if acc = Some true then equal x y else acc)
        (Some true)
        a
        b
  | Pair p1, Pair p2 ->
    (match equal p1.fst p2.fst with
     | Some true -> equal p1.snd p2.snd
     | other -> other)
  | Con c1, Con c2 ->
    if c1.name <> c2.name then Some false else all_equal c1.args c2.args
  | _ -> None

and all_equal a b =
  List.fold_left2
    (fun acc x y -> if acc = Some true then equal x y else acc)
    (Some true)
    a
    b
;;

let eval_binop (op : Tast.binop) (v1 : SO.value) (v2 : SO.value) : SO.value =
  match op, v1, v2 with
  | Plus, Int l, Int r -> Int (Int64.add l r)
  | Minus, Int l, Int r -> Int (Int64.sub l r)
  | Mul, Int l, Int r -> Int (Int64.mul l r)
  | (Div | Rem), Int _, Int 0L -> SO.fail "Division by zero"
  | Div, Int l, Int r -> Int (Int64.div l r)
  | Rem, Int l, Int r -> Int (Int64.rem l r)
  | Lt, Int l, Int r -> Bool (l < r)
  | Le, Int l, Int r -> Bool (l <= r)
  | Gt, Int l, Int r -> Bool (l > r)
  | Ge, Int l, Int r -> Bool (l >= r)
  | (Eq | Neq), _, _ ->
    (match equal v1 v2 with
     | Some b -> Bool (if op = Eq then b else not b)
     | None -> SO.fail "Cannot compare functions")
  | Cons, v, List { vs } -> List { vs = v :: vs }
  | _ ->
    SO.fail
      (Printf.sprintf
         "Invalid operands: %s and %s"
         (SO.string_of_value v1)
         (SO.string_of_value v2))
;;

let eval_unop (op : Tast.unop) (v : SO.value) : SO.value =
  match op, v with
  | Neg, Int i -> Int (Int64.neg i)
  | Not, Bool b -> Bool (not b)
  | _ -> SO.fail ("Invalid operand: " ^ SO.string_of_value v)
;;

let rec match_pat (p : Asts.Ast.pattern) (v : SO.value)
  : (string * SO.value) list option
  =
  let both p1 v1 p2 v2 =
    Option.bind (match_pat p1 v1) (fun b1 ->
      Option.map (fun b2 -> b1 @ b2) (match_pat p2 v2))
  in
  match p.pkind, v with
  | PWild, _ -> Some []
  | PVar x, v -> Some [ x, v ]
  | PInt i, Int j -> if Int64.equal i j then Some [] else None
  | PBool a, Bool b -> if a = b then Some [] else None
  | PNil, List { vs = [] } -> Some []
  | PCons { hd; tl }, List { vs = v :: vs } -> both hd v tl (List { vs })
  | PPair { fst; snd }, Pair { fst = a; snd = b } -> both fst a snd b
  | PCon { con; args }, Con { name; args = vs } when con = name ->
    List.fold_left2
      (fun acc p v ->
         Option.bind acc (fun b ->
           Option.map (fun b' -> b @ b') (match_pat p v)))
      (Some [])
      args
      vs
  | _ -> None
;;

let rec ctor name arity args =
  if List.length args = arity
  then SO.Con { name; args = List.rev args }
  else SO.Prim { name; f = (fun v -> ctor name arity (v :: args)) }
;;

let rec eval (env : SO.value E.environment) (expr : Tast.expr) : SO.value =
  match expr.kind with
  | Var id ->
    (match E.lookup_opt id env with
     | Some v -> v
     | None -> SO.fail ("Unbound variable " ^ id))
  | Con { name; arity } -> ctor name arity []
  | Int { int } -> Int int
  | Bool { bool } -> Bool bool
  | Nil -> List { vs = [] }
  | Abs { x; e } -> Closure { x; e; env; self = None }
  | App { e1; e2 } ->
    let f = eval env e1 in
    let v = eval env e2 in
    (match f with
     | Closure { x; e; env = env'; self } as c ->
       let env' =
         match self with Some f -> E.insert f c env' | None -> env'
       in
       eval (E.insert x v env') e
     | Prim { f; _ } -> f v
     | _ -> SO.fail ("Not a function: " ^ SO.string_of_value f))
  | Let { id; e1; e2; _ } ->
    let v = eval env e1 in
    eval (E.insert id v env) e2
  | BinOp { l; op = And; r } ->
    let v = eval env l in
    (match v with Bool false -> Bool false | _ -> eval env r)
  | BinOp { l; op = Or; r } ->
    let v = eval env l in
    (match v with Bool true -> Bool true | _ -> eval env r)
  | BinOp { l; op; r } ->
    let v1 = eval env l in
    let v2 = eval env r in
    eval_binop op v1 v2
  | UnOp { op; expr } ->
    let v = eval env expr in
    eval_unop op v
  | Pair { fst; snd } ->
    let v1 = eval env fst in
    let v2 = eval env snd in
    Pair { fst = v1; snd = v2 }
  | If { cond; thn; els } ->
    let c = eval env cond in
    (match c with
     | Bool true -> eval env thn
     | Bool false -> eval env els
     | _ -> SO.fail "If condition not bool")
  | LetRec { id; e1 = { kind = Abs { x; e }; _ }; e2; _ } ->
    let clo = SO.Closure { x; e; env; self = Some id } in
    eval (E.insert id clo env) e2
  | LetRec _ -> SO.fail "let rec: right-hand side is not a function"
  | Match { scrut; cases } ->
    let v = eval env scrut in
    let rec try_cases = function
      | [] -> SO.fail "match failure"
      | ({ pat; body } : Tast.case) :: rest ->
        (match match_pat pat v with
         | Some binds ->
           eval
             (List.fold_left (fun e (x, v) -> E.insert x v e) env binds)
             body
         | None -> try_cases rest)
    in
    try_cases cases
;;

let eval_program (prog : Tast.program) : SO.value =
  let res = eval (Prelude.stdlib ()) prog in
  res
;;
