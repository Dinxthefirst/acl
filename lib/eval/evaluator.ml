module Tast = Asts.Tast
module SO = Semobj
module E = Util.Env

let ( let* ) r f = match r with SO.Value v -> f v | SO.Wrong _ as w -> w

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
  | _ -> None
;;

let eval_binop (op : Tast.binop) (v1 : SO.value) (v2 : SO.value) : SO.result =
  match op, v1, v2 with
  | Plus, Int l, Int r -> Value (Int (Int64.add l r))
  | Minus, Int l, Int r -> Value (Int (Int64.sub l r))
  | Mul, Int l, Int r -> Value (Int (Int64.mul l r))
  | (Div | Rem), Int _, Int 0L -> Wrong "Division by zero"
  | Div, Int l, Int r -> Value (Int (Int64.div l r))
  | Rem, Int l, Int r -> Value (Int (Int64.rem l r))
  | Lt, Int l, Int r -> Value (Bool (l < r))
  | Le, Int l, Int r -> Value (Bool (l <= r))
  | Gt, Int l, Int r -> Value (Bool (l > r))
  | Ge, Int l, Int r -> Value (Bool (l >= r))
  | (Eq | Neq), _, _ ->
    (match equal v1 v2 with
     | Some b -> Value (Bool (if op = Eq then b else not b))
     | None -> Wrong "Cannot compare functions")
  | Cons, v, List { vs } -> Value (List { vs = v :: vs })
  | _ ->
    Wrong
      (Printf.sprintf
         "Invalid operands: %s and %s"
         (SO.string_of_value v1)
         (SO.string_of_value v2))
;;

let eval_unop (op : Tast.unop) (v : SO.value) : SO.result =
  match op, v with
  | Neg, Int i -> Value (Int (Int64.neg i))
  | Not, Bool b -> Value (Bool (not b))
  | _ -> Wrong ("Invalid operand: " ^ SO.string_of_value v)
;;

let rec eval (env : SO.value E.environment) (expr : Tast.expr) : SO.result =
  match expr.kind with
  | Var id ->
    (match E.lookup_opt id env with
     | Some v -> Value v
     | None -> Wrong ("Unbound variable " ^ id))
  | Int { int } -> Value (Int int)
  | Bool { bool } -> Value (Bool bool)
  | Nil -> Value (List { vs = [] })
  | Abs { x; e } -> Value (Closure { x; e; env })
  | App { e1; e2 } ->
    let* f = eval env e1 in
    let* v = eval env e2 in
    (match f with
     | Closure { x; e; env = env' } -> eval (E.insert x v env') e
     | Prim { f; _ } -> f v
     | _ -> Wrong ("Not a function: " ^ SO.string_of_value f))
  | Let { id; e1; e2; _ } ->
    let* v = eval env e1 in
    eval (E.insert id v env) e2
  | BinOp { l; op = And; r } ->
    let* v = eval env l in
    (match v with Bool false -> Value (Bool false) | _ -> eval env r)
  | BinOp { l; op = Or; r } ->
    let* v = eval env l in
    (match v with Bool true -> Value (Bool true) | _ -> eval env r)
  | BinOp { l; op; r } ->
    let* v1 = eval env l in
    let* v2 = eval env r in
    eval_binop op v1 v2
  | UnOp { op; expr } ->
    let* v = eval env expr in
    eval_unop op v
  | Pair { fst; snd } ->
    let* v1 = eval env fst in
    let* v2 = eval env snd in
    Value (Pair { fst = v1; snd = v2 })
  | If { cond; thn; els } ->
    let* c = eval env cond in
    (match c with
     | Bool true -> eval env thn
     | Bool false -> eval env els
     | _ -> Wrong "If condition not bool")
;;

let eval_program (prog : Tast.program) : SO.result =
  let res = eval (Prelude.stdlib ()) prog in
  res
;;
