module Tast = Asts.Tast
module TE = Util.Env
open Asts.Types

let builtins : (string * Tast.typeScheme) list = []

let stdlib () =
  List.fold_left
    (fun env (id, scheme) -> TE.insert id scheme env)
    (TE.init_env ())
    builtins
;;
