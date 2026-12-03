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
  | TPair { fst; snd } -> TPair { fst = apply sub fst; snd = apply sub snd }
  | TCon { name; args } -> TCon { name; args = List.map (apply sub) args }
;;

let apply_sigma (sub : subst) (Tast.Forall { vars; tp }) : Tast.typeScheme =
  let sub' = List.fold_left (fun s v -> SubstMap.remove v s) sub vars in
  Tast.Forall { vars; tp = apply sub' tp }
;;

let rec apply_expr sub (e : Tast.expr) : Tast.expr =
  let kind : Tast.expr_kind =
    match e.kind with
    | (Var _ | Int _ | Bool _ | Nil | Con _) as k -> k
    | Abs { x; e } -> Abs { x; e = apply_expr sub e }
    | App { e1; e2 } ->
      App { e1 = apply_expr sub e1; e2 = apply_expr sub e2 }
    | Let { id; scheme; e1; e2 } ->
      Let
        { id
        ; scheme = apply_sigma sub scheme
        ; e1 = apply_expr sub e1
        ; e2 = apply_expr sub e2
        }
    | BinOp { l; op; r } ->
      BinOp { l = apply_expr sub l; op; r = apply_expr sub r }
    | UnOp { op; expr } -> UnOp { op; expr = apply_expr sub expr }
    | Pair { fst; snd } ->
      Pair { fst = apply_expr sub fst; snd = apply_expr sub snd }
    | If { cond; thn; els } ->
      If
        { cond = apply_expr sub cond
        ; thn = apply_expr sub thn
        ; els = apply_expr sub els
        }
    | LetRec { id; scheme; e1; e2 } ->
      LetRec
        { id
        ; scheme = apply_sigma sub scheme
        ; e1 = apply_expr sub e1
        ; e2 = apply_expr sub e2
        }
    | Match { scrut; cases } ->
      Match
        { scrut = apply_expr sub scrut
        ; cases =
            List.map
              (fun ({ pat; body } : Tast.case) ->
                 ({ pat; body = apply_expr sub body } : Tast.case))
              cases
        }
  in
  { e with kind; tp = apply sub e.tp }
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
