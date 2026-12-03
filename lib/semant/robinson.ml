module Tast = Asts.Tast
module Ast = Asts.Ast
module TE = Util.Env
module Sub = Substitution
module Unparser = Asts.Unparser
open Asts.Types

exception Type_error of Asts.Position.position * string
exception Unify_error of Tast.tau * Tast.tau

let ( @@@ ) s2 s1 = Sub.apply_subst s2 s1
let c = ref 0

let fresh_tyVar () =
  let t = !c in
  let () = c := t + 1 in
  Tast.TyVar ("t" ^ string_of_int (t + 1))
;;

(** 
    https://en.wikipedia.org/wiki/Unification_(computer_science)#Examples_of_syntactic_unification_of_first-order_terms
*)
let rec unify (tau1 : Tast.tau) (tau2 : Tast.tau) : Sub.subst =
  match tau1, tau2 with
  | _ when tau1 = tau2 -> Sub.id ()
  | Tast.TyVar alpha, _ when occurs tau2 alpha ->
    raise (Unify_error (tau1, tau2))
  | Tast.TyVar alpha, _ -> Sub.add_subst (Sub.id ()) alpha tau2
  | _, Tast.TyVar _ -> unify tau2 tau1
  | ( Tast.TFunc { intp = intp1; outtp = outtp1 }
    , Tast.TFunc { intp = intp2; outtp = outtp2 } ) ->
    let s1 = unify intp1 intp2 in
    let s2 = unify (Sub.apply s1 outtp1) (Sub.apply s1 outtp2) in
    s2 @@@ s1
  | TList { tp = tp1 }, TList { tp = tp2 } -> unify tp1 tp2
  | TPair p1, TPair p2 ->
    let s1 = unify p1.fst p2.fst in
    let s2 = unify (Sub.apply s1 p1.snd) (Sub.apply s1 p2.snd) in
    s2 @@@ s1
  | _ -> raise (Unify_error (tau1, tau2))

and occurs (tau : Tast.tau) (alpha : Tast.tyVar) : bool =
  match tau with
  | TyCon _ -> false
  | TyVar a -> a = alpha
  | TFunc { intp; outtp } -> occurs intp alpha || occurs outtp alpha
  | TList { tp } -> occurs tp alpha
  | TPair { fst; snd } -> occurs fst alpha || occurs snd alpha
;;

let unify_at loc t1 t2 =
  try unify t1 t2 with
  | Unify_error (a, b) ->
    raise
      (Type_error
         ( loc
         , Printf.sprintf
             "cannot unify %s with %s"
             (Unparser.string_of_type a)
             (Unparser.string_of_type b) ))
;;

let instantiate (Tast.Forall { vars; tp }) : Tast.tau =
  let sub =
    List.fold_left
      (fun s v -> Sub.add_subst s v (fresh_tyVar ()))
      (Sub.id ())
      vars
  in
  Sub.apply sub tp
;;

module StringMap = Map.Make (String)

module TyVarSet = Set.Make (struct
    type t = Tast.tyVar

    let compare = compare
  end)

let free_tyVar_of_tau (tau : Tast.tau) : TyVarSet.t =
  let rec aux acc t =
    match t with
    | Tast.TyCon _ -> acc
    | Tast.TyVar var -> TyVarSet.add var acc
    | Tast.TFunc { intp; outtp } ->
      TyVarSet.union (aux acc intp) (aux acc outtp)
    | Tast.TList { tp } -> aux acc tp
    | Tast.TPair { fst; snd } -> TyVarSet.union (aux acc fst) (aux acc snd)
  in
  aux TyVarSet.empty tau
;;

let free_tyVar_of_scheme (Tast.Forall { vars; tp }) : TyVarSet.t =
  TyVarSet.diff (free_tyVar_of_tau tp) (TyVarSet.of_list vars)
;;

let tyVar_of_env (env : Tast.typeScheme TE.environment) =
  let { TE.vars } = env in
  StringMap.fold
    (fun _ scheme acc -> TyVarSet.union (free_tyVar_of_scheme scheme) acc)
    vars
    TyVarSet.empty
;;

let generalize env (tau : Tast.tau) : Tast.typeScheme =
  let vars =
    TyVarSet.diff (free_tyVar_of_tau tau) (tyVar_of_env env)
    |> TyVarSet.elements
  in
  Tast.Forall { vars; tp = tau }
;;

let binop_scheme : Tast.binop -> Tast.typeScheme = function
  | Plus | Minus | Mul | Div | Rem -> mono (int @-> int @-> int)
  | Lt | Le | Gt | Ge -> mono (int @-> int @-> bool)
  | And | Or -> mono (bool @-> bool @-> bool)
  | Eq | Neq -> poly (a @-> a @-> bool)
  | Cons -> poly (a @-> list a @-> list a)
;;

let unop_scheme : Tast.unop -> Tast.typeScheme = function
  | Neg -> mono (int @-> int)
  | Not -> mono (bool @-> bool)
;;

let rec infer_type env (expr : Ast.expr) : Sub.subst * Tast.tau * Tast.expr =
  let node tp kind = tp, Tast.{ kind; tp; loc = expr.loc } in
  match expr.kind with
  | Int { int = i } ->
    let tp, e = node int (Int { int = i }) in
    Sub.id (), tp, e
  | Bool { bool = b } ->
    let tp, e = node bool (Bool { bool = b }) in
    Sub.id (), tp, e
  | Var id ->
    let scheme =
      match TE.lookup_opt id env with
      | Some s -> s
      | None -> raise (Type_error (expr.loc, "unbound variable " ^ id))
    in
    let tp, e = node (instantiate scheme) (Var id) in
    Sub.id (), tp, e
  | Nil ->
    let tp, e = node (list (fresh_tyVar ())) Nil in
    Sub.id (), tp, e
  | Abs { x = xid; e } ->
    let t = fresh_tyVar () in
    let env' = TE.insert xid (mono t) env in
    let s1, tau, e = infer_type env' e in
    let tp, e = node (Sub.apply s1 t @-> tau) (Abs { x = xid; e }) in
    s1, tp, e
  | App { e1; e2 } ->
    let s1, tau1, e1 = infer_type env e1 in
    let s2, tau2, e2 = infer_type (Sub.apply_env s1 env) e2 in
    let alpha = fresh_tyVar () in
    let s3 = s2 @@@ s1 in
    let s4 = unify_at expr.loc (Sub.apply s3 tau1) (tau2 @-> alpha) in
    let s5 = s4 @@@ s3 in
    let tp, e = node (Sub.apply s5 alpha) (App { e1; e2 }) in
    s5, tp, e
  | Let { id; e1; e2 } ->
    let s1, tau1, e1 = infer_type env e1 in
    let env' = Sub.apply_env s1 env in
    let scheme = generalize env' tau1 in
    let env'' = TE.insert id scheme env' in
    let s2, tau2, e2 = infer_type env'' e2 in
    let tp, e = node tau2 (Tast.Let { id; scheme; e1; e2 }) in
    s2 @@@ s1, tp, e
  | BinOp { l; op; r } ->
    let s1, ltp, l = infer_type env l in
    let s2, rtp, r = infer_type (Sub.apply_env s1 env) r in
    let res = fresh_tyVar () in
    let s3 = s2 @@@ s1 in
    let s4 =
      unify_at
        expr.loc
        (instantiate (binop_scheme op))
        (Sub.apply s3 ltp @-> rtp @-> res)
    in
    let s = s4 @@@ s3 in
    let tp, e = node (Sub.apply s res) (BinOp { l; op; r }) in
    s, tp, e
  | UnOp { op; expr } ->
    let s1, etp, expr = infer_type env expr in
    let res = fresh_tyVar () in
    let s2 =
      unify_at expr.loc (instantiate (unop_scheme op)) (etp @-> res)
    in
    let s = s2 @@@ s1 in
    let tp, e = node (Sub.apply s res) (UnOp { op; expr }) in
    s, tp, e
  | Pair { fst; snd } ->
    let s1, tau1, fst = infer_type env fst in
    let s2, tau2, snd = infer_type (Sub.apply_env s1 env) snd in
    let tp, e =
      node
        (Tast.TPair { fst = Sub.apply s2 tau1; snd = tau2 })
        (Tast.Pair { fst; snd })
    in
    s2 @@@ s1, tp, e
  | If { cond; thn; els } ->
    let s1, tc, cond = infer_type env cond in
    let s2 = unify_at cond.loc tc (Tast.TyCon Tast.Bool) in
    let s = s2 @@@ s1 in
    let s3, tt, thn = infer_type (Sub.apply_env s env) thn in
    let s = s3 @@@ s in
    let s4, te, els = infer_type (Sub.apply_env s env) els in
    let s = s4 @@@ s in
    let s5 = unify_at els.loc (Sub.apply s4 tt) te in
    let s = s5 @@@ s in
    let tp, e = node (Sub.apply s tt) (Tast.If { cond; thn; els }) in
    s, tp, e
  | LetRec { id; e1 = { kind = Abs _; _ } as e1; e2 } ->
    let alpha = fresh_tyVar () in
    let s1, tau1, e1 = infer_type (TE.insert id (mono alpha) env) e1 in
    let s2 = unify_at e1.loc (Sub.apply s1 alpha) tau1 in
    let s = s2 @@@ s1 in
    let env' = Sub.apply_env s env in
    let scheme = generalize env' (Sub.apply s tau1) in
    let s3, tau2, e2 = infer_type (TE.insert id scheme env') e2 in
    let tp, e = node tau2 (LetRec { id; scheme; e1; e2 }) in
    s3 @@@ s, tp, e
  | LetRec { e1; _ } ->
    raise
      (Type_error (e1.loc, "right-hand side of let rec must be a function"))
;;

let infer_program (expr : Ast.program) : Tast.program =
  c := 0;
  let env = Prelude.stdlib () in
  let s, _, texpr = infer_type env expr in
  Sub.apply_expr s texpr
;;
