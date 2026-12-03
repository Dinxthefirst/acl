module Tast = Tast

let int = Tast.TyCon Tast.Int
let bool = Tast.TyCon Tast.Bool
let a = Tast.TyVar "a"
let list t = Tast.TList { tp = t }
let ( @-> ) intp outtp = Tast.TFunc { intp; outtp }
let mono tp = Tast.Forall { vars = []; tp }
let poly tp = Tast.Forall { vars = [ "a" ]; tp }
