module Tast = Asts.Tast
module Unparser = Asts.Unparser
module E = Util.Env
module StringMap = Map.Make (String)

exception Runtime_error of string

let fail msg = raise (Runtime_error msg)

(* Sematic Objects (Dynamic Semantics) *)
type value =
  | Int of int64
  | Bool of bool
  | Closure of
      { x : Tast.ident
      ; e : Tast.expr
      ; env : value E.environment
      ; self : Tast.ident option
      }
  | List of { vs : value list }
  | Pair of
      { fst : value
      ; snd : value
      }
  | Con of
      { name : string
      ; args : value list
      }
  | Prim of
      { name : string
      ; f : value -> value
      }

let rec string_of_value = function
  | Int int -> Int64.to_string int
  | Bool bool -> string_of_bool bool
  | Closure _ | Prim _ -> "<fun>"
  | List { vs } ->
    "[" ^ String.concat "; " (List.map string_of_value vs) ^ "]"
  | Pair { fst; snd } ->
    "(" ^ string_of_value fst ^ "," ^ string_of_value snd ^ ")"
  | Con { name; args } ->
    name ^ " " ^ String.concat " " (List.map string_of_value args)
;;
