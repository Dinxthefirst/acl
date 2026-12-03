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
  | TCon c1, TCon c2
    when c1.name = c2.name && List.length c1.args = List.length c2.args ->
    List.fold_left2
      (fun s a b -> unify (Sub.apply s a) (Sub.apply s b) @@@ s)
      (Sub.id ())
      c1.args
      c2.args
  | _ -> raise (Unify_error (tau1, tau2))

and occurs (tau : Tast.tau) (alpha : Tast.tyVar) : bool =
  match tau with
  | TyCon _ -> false
  | TyVar a -> a = alpha
  | TFunc { intp; outtp } -> occurs intp alpha || occurs outtp alpha
  | TList { tp } -> occurs tp alpha
  | TPair { fst; snd } -> occurs fst alpha || occurs snd alpha
  | TCon { args; _ } -> List.exists (fun t -> occurs t alpha) args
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
    | Tast.TCon { args; _ } -> List.fold_left aux acc args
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

let check_linear (p : Ast.pattern) binds =
  let names = List.map fst binds in
  if List.length (List.sort_uniq compare names) <> List.length names
  then raise (Type_error (p.ploc, "variable bound twice in pattern"))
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

module SMap = Map.Make (String)

let err loc msg = raise (Type_error (loc, msg))

let check_unique loc what names =
  if List.length (List.sort_uniq compare names) <> List.length names
  then err loc ("duplicate " ^ what)
;;

(* number of constructor args = arrows along the result spine *)
let rec arity = function
  | Tast.TFunc { outtp; _ } -> 1 + arity outtp
  | _ -> 0
;;

let rec infer_pat env (p : Ast.pattern)
  : Sub.subst * Tast.tau * (Ast.ident * Tast.tau) list
  =
  match p.pkind with
  | PWild -> Sub.id (), fresh_tyVar (), []
  | PVar x ->
    let a = fresh_tyVar () in
    Sub.id (), a, [ x, a ]
  | PInt _ -> Sub.id (), int, []
  | PBool _ -> Sub.id (), bool, []
  | PNil -> Sub.id (), list (fresh_tyVar ()), []
  | PPair { fst; snd } ->
    let s1, t1, b1 = infer_pat env fst in
    let s2, t2, b2 = infer_pat env snd in
    let s = s2 @@@ s1 in
    s, pair (Sub.apply s t1) (Sub.apply s t2), b1 @ b2
  | PCons { hd; tl } ->
    let s1, t1, b1 = infer_pat env hd in
    let s2, t2, b2 = infer_pat env tl in
    let s = s2 @@@ s1 in
    let s =
      unify_at tl.ploc (Sub.apply s t2) (list (Sub.apply s t1)) @@@ s
    in
    s, Sub.apply s t2, b1 @ b2
  | PCon { con; args } ->
    let scheme =
      match TE.lookup_opt con env with
      | Some s -> s
      | None -> err p.ploc ("unknown constructor " ^ con)
    in
    let (Tast.Forall { tp = scheme_tp; _ }) = scheme in
    let n = arity scheme_tp in
    if n <> List.length args
    then
      err
        p.ploc
        (Printf.sprintf
           "constructor %s expects %d argument(s), got %d"
           con
           n
           (List.length args));
    let rec go s fn binds = function
      | [] -> s, Sub.apply s fn, binds
      | (a : Ast.pattern) :: rest ->
        let sa, ta, ba = infer_pat env a in
        let s = sa @@@ s in
        (match Sub.apply s fn with
         | Tast.TFunc { intp; outtp } ->
           let s = unify_at a.ploc intp (Sub.apply s ta) @@@ s in
           go s outtp (binds @ ba) rest
         | _ -> assert false)
    in
    go (Sub.id ()) (instantiate scheme) [] args
;;

let rec elab (types : int SMap.t) (params : string list) (t : Ast.ty_expr)
  : Tast.tau
  =
  let go = elab types params in
  match t.tkind with
  | TEName { name; args = [] } when List.mem name params -> Tast.TyVar name
  | TEName { name = "int"; args = [] } -> int
  | TEName { name = "bool"; args = [] } -> bool
  | TEName { name; args } ->
    (match SMap.find_opt name types with
     | None -> err t.tloc ("unknown type or type variable '" ^ name ^ "'")
     | Some n when n <> List.length args ->
       err
         t.tloc
         (Printf.sprintf
            "type %s expects %d argument(s), got %d"
            name
            n
            (List.length args))
     | Some _ -> Tast.TCon { name; args = List.map go args })
  | TEArrow (a, b) -> go a @-> go b
  | TEPair (a, b) -> pair (go a) (go b)
  | TEList a -> list (go a)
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
  | Con name ->
    (match TE.lookup_opt name env with
     | None -> err expr.loc ("unknown constructor " ^ name)
     | Some (Tast.Forall { tp = scheme_tp; _ } as scheme) ->
       let tp, e =
         node (instantiate scheme) (Con { name; arity = arity scheme_tp })
       in
       Sub.id (), tp, e)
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
  | Match { scrut; cases } ->
    let s, ts, scrut = infer_type env scrut in
    let res = fresh_tyVar () in
    let s, cases =
      List.fold_left
        (fun (s, acc) ({ pat; body } : Ast.case) ->
           let sp, tp, binds = infer_pat env pat in
           check_linear pat binds;
           let s = sp @@@ s in
           let s =
             unify_at pat.ploc (Sub.apply s tp) (Sub.apply s ts) @@@ s
           in
           let env' =
             List.fold_left
               (fun e (x, t) -> TE.insert x (mono (Sub.apply s t)) e)
               (Sub.apply_env s env)
               binds
           in
           let sb, tb, body = infer_type env' body in
           let s = sb @@@ s in
           let s = unify_at body.loc (Sub.apply s res) tb @@@ s in
           s, ({ pat; body } : Tast.case) :: acc)
        (s, [])
        cases
    in
    let tp, e =
      node (Sub.apply s res) (Match { scrut; cases = List.rev cases })
    in
    s, tp, e
;;

let process_decls env (decls : Ast.type_decl list) =
  (* pass 1: register all type names first, so types can be (mutually)
     recursive *)
  let types =
    List.fold_left
      (fun types (d : Ast.type_decl) ->
         if
           List.mem d.tname [ "int"; "bool"; "list" ]
           || SMap.mem d.tname types
         then err d.dloc ("type " ^ d.tname ^ " is already defined");
         check_unique d.dloc "type parameter" d.params;
         SMap.add d.tname (List.length d.params) types)
      SMap.empty
      decls
  in
  (* pass 2: each constructor becomes ∀params. arg1 -> ... -> argn -> T
     params *)
  List.fold_left
    (fun env (d : Ast.type_decl) ->
       let result =
         Tast.TCon
           { name = d.tname
           ; args = List.map (fun p -> Tast.TyVar p) d.params
           }
       in
       List.fold_left
         (fun env (c : Ast.ctor_decl) ->
            if Option.is_some (TE.lookup_opt c.cname env)
            then err c.cloc ("constructor " ^ c.cname ^ " is already defined");
            let tp =
              List.fold_right
                (fun a acc -> elab types d.params a @-> acc)
                c.cargs
                result
            in
            TE.insert c.cname (Tast.Forall { vars = d.params; tp }) env)
         env
         d.ctors)
    env
    decls
;;

let infer_with_env env (prog : Ast.program) : Tast.program =
  let env = process_decls env prog.decls in
  let s, _, texpr = infer_type env prog.body in
  Sub.apply_expr s texpr
;;

let infer_program ~env (prog : Ast.program) : Tast.program =
  c := 0;
  infer_with_env env prog
;;
