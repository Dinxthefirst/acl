module E = Util.Env
module SO = Semobj

let list_prim name f =
  ( name
  , SO.Prim
      { name
      ; f =
          (function
            | SO.List { vs } -> f vs
            | v ->
              SO.fail (name ^ ": expected list, got " ^ SO.string_of_value v))
      } )
;;

let pair_prim name f =
  ( name
  , SO.Prim
      { name
      ; f =
          (function
            | SO.Pair { fst; snd } -> f fst snd
            | v ->
              SO.fail (name ^ ": expected pair, got " ^ SO.string_of_value v))
      } )
;;

let builtins =
  [ list_prim "rev" (fun vs -> SO.List { vs = List.rev vs })
  ; list_prim "hd" (function v :: _ -> v | [] -> SO.fail "hd: empty list")
  ; list_prim "tl" (function
      | _ :: vs -> SO.List { vs }
      | [] -> SO.fail "tl: empty list")
  ; list_prim "is_empty" (fun vs ->
      SO.Bool (match vs with [] -> true | _ -> false))
  ; pair_prim "fst" (fun x _ -> x)
  ; pair_prim "snd" (fun _ y -> y)
  ]
;;

let stdlib () =
  List.fold_left
    (fun env (id, v) -> E.insert id v env)
    (E.init_env ())
    builtins
;;
