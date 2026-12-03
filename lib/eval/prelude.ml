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
              SO.Wrong (name ^ ": expected list, got " ^ SO.string_of_value v))
      } )
;;

let pair_prim name f =
  ( name
  , SO.Prim
      { name
      ; f =
          (function
            | SO.Pair { fst; snd } -> SO.Value (f fst snd)
            | v ->
              SO.Wrong (name ^ ": expected pair, got " ^ SO.string_of_value v))
      } )
;;

let builtins =
  [ list_prim "rev" (fun vs -> SO.Value (SO.List { vs = List.rev vs }))
  ; list_prim "hd" (function
      | v :: _ -> SO.Value v
      | [] -> SO.Wrong "hd: empty list")
  ; list_prim "tl" (function
      | _ :: vs -> SO.Value (SO.List { vs })
      | [] -> SO.Wrong "tl: empty list")
  ; list_prim "null" (fun vs ->
      SO.Value (SO.Bool (match vs with [] -> true | _ -> false)))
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
