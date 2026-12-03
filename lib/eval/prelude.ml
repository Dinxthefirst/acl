module E = Util.Env
module SO = Semobj

(* let list_prim name f = ( name , SO.Prim { name ; f = (function | SO.List {
   vs } -> f vs | v -> SO.fail (name ^ ": expected list, got " ^
   SO.string_of_value v)) } ) ;;

   let pair_prim name f = ( name , SO.Prim { name ; f = (function | SO.Pair {
   fst; snd } -> f fst snd | v -> SO.fail (name ^ ": expected pair, got " ^
   SO.string_of_value v)) } ) ;; *)

let builtins : (string * SO.value) list = []

let stdlib () =
  List.fold_left
    (fun env (id, v) -> E.insert id v env)
    (E.init_env ())
    builtins
;;
