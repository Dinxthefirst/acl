module Tast = Asts.Tast
module TE = Util.Env

exception SubstitutionError of string

module SubstMap = Map.Make (String)

type subst = Tast.tau SubstMap.t

let id () : subst = SubstMap.empty

let add_subst (sub : subst) (v : Tast.tyVar) (tau : Tast.tau) : subst =
  SubstMap.add v tau sub
;;

let rec apply (sub : subst) (tau : Tast.tau) : Tast.tau =
  match tau with
  | TyVar v ->
    (match SubstMap.find_opt v sub with Some t -> t | None -> tau)
  | TyCon _ -> tau
  | TFunc { intp; outtp } ->
    TFunc { intp = apply sub intp; outtp = apply sub outtp }
  | TList { tp } -> TList { tp = apply sub tp }
;;

let apply_sigma (sub : subst) (Tast.Forall { vars; tp }) : Tast.typeScheme =
  let sub' = List.fold_left (fun s v -> SubstMap.remove v s) sub vars in
  Tast.Forall { vars; tp = apply sub' tp }
;;

let rec apply_expr (sub : subst) (expr : Tast.expr) : Tast.expr =
  match expr with
  | Int _ | Bool _ -> expr
  | Var { id; tp } -> Var { id; tp = apply sub tp }
  | Abs { x; e; tp } -> Abs { x; e = apply_expr sub e; tp = apply sub tp }
  | App { e1; e2; tp } ->
    App { e1 = apply_expr sub e1; e2 = apply_expr sub e2; tp = apply sub tp }
  | Let { id; scheme; e1; e2; tp } ->
    Let
      { id
      ; scheme = apply_sigma sub scheme
      ; e1 = apply_expr sub e1
      ; e2 = apply_expr sub e2
      ; tp = apply sub tp
      }
  | BinOp { l; op; r; tp } ->
    BinOp
      { l = apply_expr sub l; op; r = apply_expr sub r; tp = apply sub tp }
  | UnOp { op; expr; tp } ->
    UnOp { op; expr = apply_expr sub expr; tp = apply sub tp }
  | Nil { tp } -> Nil { tp = apply sub tp }
;;

let apply_env sub (env : Tast.typeScheme TE.environment) =
  { TE.vars = TE.StringMap.map (apply_sigma sub) env.vars }
;;

let apply_subst (sub2 : subst) (sub1 : subst) : subst =
  SubstMap.merge
    (fun _ s1 s2 ->
       match s1, s2 with
       | Some x, _ -> Some (apply sub2 x) (*both in s1 and s2*)
       | _, Some y -> Some y
       | None, None -> None)
    sub1
    sub2
;;
