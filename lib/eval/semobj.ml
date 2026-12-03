module Tast = Asts.Tast
module Unparser = Asts.Unparser
module E = Util.Env
module StringMap = Map.Make (String)

(* Sematic Objects (Dynamic Semantics) *)
type value =
  | Int of int64
  | Bool of bool
  | Closure of
      { x : Tast.ident
      ; e : Tast.expr
      ; env : value E.environment
      }
  | List of { vs : value list }
  | Pair of
      { fst : value
      ; snd : value
      }
  | Prim of
      { name : string
      ; f : value -> result
      }

and result =
  | Value of value
  | Wrong of string

let rec string_of_value = function
  | Int int -> Int64.to_string int
  | Bool bool -> string_of_bool bool
  | Closure _ | Prim _ -> "<fun>"
  | List { vs } ->
    "[" ^ String.concat "; " (List.map string_of_value vs) ^ "]"
  | Pair { fst; snd } ->
    "(" ^ string_of_value fst ^ "," ^ string_of_value snd ^ ")"
;;

let string_of_result = function
  | Value v -> string_of_value v
  | Wrong s -> "Wrong: " ^ s
;;
