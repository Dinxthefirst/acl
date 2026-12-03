module Tast = Asts.Tast
module TE = Util.Env
open Asts.Types

let builtins =
  [ "rev", poly (list a @-> list a)
  ; "hd", poly (list a @-> a)
  ; "tl", poly (list a @-> list a)
  ; "is_empty", poly (list a @-> bool)
  ; "fst", poly2 (pair a b @-> a)
  ; "snd", poly2 (pair a b @-> b)
  ]
;;

let stdlib () =
  List.fold_left
    (fun env (id, scheme) -> TE.insert id scheme env)
    (TE.init_env ())
    builtins
;;
