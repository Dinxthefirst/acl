module Robinson = Semant.Robinson
module Evaluator = Eval.Evaluator
module Env = Util.Env

(* Each entry is a complete ACL program whose value is the function. Later
   entries may use earlier ones. *)
let sources : (string * string) list =
  [ "hd", "let hd xs = match xs with x :: _ -> x in hd"
  ; "tl", "let tl xs = match xs with _ :: r -> r in tl"
  ; "is_empty", "let null xs = match xs with [] -> true | _ -> false in null"
  ; "fst", "let fst p = match p with (x, _) -> x in fst"
  ; "snd", "let snd p = match p with (_, y) -> y in snd"
  ; ( "map"
    , "let rec map f xs = match xs with [] -> [] | x :: r -> f x :: map f r \
       in map" )
  ; ( "filter"
    , "let rec filter p xs = match xs with [] -> [] | x :: r -> if p x then \
       x :: filter p r else filter p r in filter" )
  ; ( "foldl"
    , "let rec foldl f acc xs = match xs with [] -> acc | x :: r -> foldl f \
       (f acc x) r in foldl" )
  ; "rev", "let rev xs = foldl (\\acc x -> x :: acc) [] xs in rev"
  ; ( "length"
    , "let rec length xs = match xs with [] -> 0 | _ :: r -> 1 + length r \
       in length" )
  ]
;;

let load (tenv, venv) (name, src) =
  let prog =
    Parsing.Parse.from_string ~file:("<library:" ^ name ^ ">") src
  in
  let texpr = Robinson.infer_with_env tenv prog in
  let scheme = Robinson.generalize tenv texpr.tp in
  let v = Evaluator.eval venv texpr in
  Env.insert name scheme tenv, Env.insert name v venv
;;

let initial_envs () =
  List.fold_left
    load
    (Semant.Prelude.stdlib (), Eval.Prelude.stdlib ())
    sources
;;
