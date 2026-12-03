module Tast = Asts.Tast
module Ast = Asts.Ast
module TE = Util.Env
module Sub = Substitution
module Unparser = Asts.Unparser
open Asts.Types

exception Type_error of string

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
    raise (Type_error "infinite type checking")
  | Tast.TyVar alpha, _ -> Sub.add_subst (Sub.id ()) alpha tau2
  | _, Tast.TyVar _ -> unify tau2 tau1
  | ( Tast.TFunc { intp = intp1; outtp = outtp1 }
    , Tast.TFunc { intp = intp2; outtp = outtp2 } ) ->
    let s1 = unify intp1 intp2 in
    let s2 = unify (Sub.apply s1 outtp1) (Sub.apply s1 outtp2) in
    s2 @@@ s1
  | TList { tp = tp1 }, TList { tp = tp2 } -> unify tp1 tp2
  | _ ->
    raise
      (Type_error
         (Printf.sprintf
            "Error unifying %s with %s"
            (Unparser.string_of_type tau1)
            (Unparser.string_of_type tau2)))

and occurs (tau : Tast.tau) (alpha : Tast.tyVar) : bool =
  match tau with
  | TyCon _ -> false
  | TyVar a -> a = alpha
  | TFunc { intp; outtp } -> occurs intp alpha || occurs outtp alpha
  | TList { tp } -> occurs tp alpha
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
  match expr with
  | Int { int = i } -> Sub.id (), int, Tast.Int { int = i }
  | Bool { bool = b } -> Sub.id (), bool, Tast.Bool { bool = b }
  | Var id ->
    let tp = TE.lookup id env in
    let instantiation = instantiate tp in
    Sub.id (), instantiation, Tast.Var { id; tp = instantiation }
  | Abs { x = xid; e } ->
    let t = fresh_tyVar () in
    let env' = TE.insert xid (mono t) env in
    let s1, tau, e = infer_type env' e in
    let tp = Sub.apply s1 t @-> tau in
    s1, tp, Tast.Abs { x = xid; e; tp }
  | App { e1; e2 } ->
    let s1, tau1, e1 = infer_type env e1 in
    let s2, tau2, e2 = infer_type (Sub.apply_env s1 env) e2 in
    let alpha = fresh_tyVar () in
    let s3 = s2 @@@ s1 in
    let s4 = unify (Sub.apply s3 tau1) (tau2 @-> alpha) in
    let s5 = s4 @@@ s3 in
    let tp = Sub.apply s5 alpha in
    s5, tp, Tast.App { e1; e2; tp }
  | Let { id; e1; e2 } ->
    let s1, tau1, e1 = infer_type env e1 in
    let env' = Sub.apply_env s1 env in
    let scheme = generalize env' tau1 in
    let env'' = TE.insert id scheme env' in
    let s2, tau2, e2 = infer_type env'' e2 in
    s2 @@@ s1, tau2, Tast.Let { id; scheme; e1; e2; tp = tau2 }
  | BinOp { l; op; r } ->
    let s1, ltp, l = infer_type env l in
    let s2, rtp, r = infer_type (Sub.apply_env s1 env) r in
    let res = fresh_tyVar () in
    let s3 = s2 @@@ s1 in
    let s4 =
      unify (instantiate (binop_scheme op)) (Sub.apply s3 ltp @-> rtp @-> res)
    in
    let s = s4 @@@ s3 in
    let tp = Sub.apply s res in
    s, tp, Tast.BinOp { l; op; r; tp }
  | UnOp { op; expr } ->
    let s1, etp, expr = infer_type env expr in
    let res = fresh_tyVar () in
    let s2 = unify (instantiate (unop_scheme op)) (etp @-> res) in
    let s = s2 @@@ s1 in
    let tp = Sub.apply s res in
    s, tp, Tast.UnOp { op; expr; tp }
  | Nil ->
    let tp = list (fresh_tyVar ()) in
    Sub.id (), tp, Tast.Nil { tp }
;;

let infer_program (expr : Ast.program) : Tast.program =
  c := 0;
  let env = Prelude.stdlib () in
  let s, _, texpr = infer_type env expr in
  Sub.apply_expr s texpr
;;
