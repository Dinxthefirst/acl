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
;;

let _debug_string_of_value = function
  | Int int -> Int64.to_string int
  | Bool bool -> string_of_bool bool
  | Closure { x; e; env } ->
    "Closure { x = "
    ^ x
    ^ "; e = "
    ^ Unparser.string_of_expr e
    ^ "; "
    ^ E.string_of_env string_of_value env
    ^ " }"
  | List { vs } ->
    "[" ^ String.concat "; " (List.map string_of_value vs) ^ "]"
  | Prim _ -> ""
;;

let string_of_result = function
  | Value v -> string_of_value v
  | Wrong s -> "Wrong: " ^ s
;;
