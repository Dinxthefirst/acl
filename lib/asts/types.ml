module Tast = Tast

let int = Tast.TyCon Tast.Int
let bool = Tast.TyCon Tast.Bool
let a = Tast.TyVar "a"
let b = Tast.TyVar "b"
let list t = Tast.TList { tp = t }
let ( @-> ) intp outtp = Tast.TFunc { intp; outtp }
let mono tp = Tast.Forall { vars = []; tp }
let poly tp = Tast.Forall { vars = [ "a" ]; tp }
let pair x y = Tast.TPair { fst = x; snd = y }
let poly2 tp = Tast.Forall { vars = [ "a"; "b" ]; tp }
