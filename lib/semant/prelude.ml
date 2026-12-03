module Tast = Asts.Tast
module TE = Util.Env
open Asts.Types

let builtins =
  [ "rev", poly (list a @-> list a)
  ; "hd", poly (list a @-> a)
  ; "tl", poly (list a @-> list a)
  ; "null", poly (list a @-> bool)
  ]
;;

let stdlib () =
  List.fold_left
    (fun env (id, scheme) -> TE.insert id scheme env)
    (TE.init_env ())
    builtins
;;
