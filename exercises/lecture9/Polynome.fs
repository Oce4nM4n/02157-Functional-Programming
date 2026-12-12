//Vector implementation
module Polynome

type Poly =
 | Poly of int list

 static member (+) (Poly P, Poly Q) = addP (Poly P) (Poly Q)
 static member (*) ((a:int), Poly P) = mulC a (Poly P)
 static member (*) (Poly P, Poly Q) = mul (Poly P) (Poly Q)

let rec mulC c pol =
 match pol with
 | Poly [] -> Poly []
 | Poly (p::ps) ->
     let (Poly rest) = mulC c (Poly ps)
     Poly ((c*p)::rest)

let rec mulX pol =
 match pol with
 | Poly [] -> Poly [0]
 | Poly (p::ps) -> Poly (0::p::ps)

let rec addP p1 p2 =
 match (p1,p2) with
 | (_, Poly []) -> p1
 | (Poly [],_) -> p2
 | (Poly (x::xs), Poly (y::ys)) ->
     let (Poly rest) = addP (Poly xs) (Poly ys)
     Poly ((x+y)::rest)

let rec mul p1 p2 =
 match (p1,p2) with
 | (Poly [],_) -> Poly []
 | (_,Poly []) -> Poly []
 | (Poly [0],_) -> Poly []
 | (_,Poly [0]) -> Poly []
 | (Poly (x::xs), Poly (y::ys)) ->
     addP (mulC x p2) (mulX (mul (Poly xs) p2))
