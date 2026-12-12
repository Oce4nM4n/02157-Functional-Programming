// vector signature
module Polynome

[<Sealed>]
type Poly =
 | Poly of int list

 static member (+): Poly * Poly -> Poly
 static member (*): int * Poly -> Poly
 static member (*): Poly * Poly -> Poly

val mulC : int * Poly -> Poly
val mulX: Poly -> Poly
val addP : Poly * Poly -> Poly
val mul : Poly * Poly -> Poly
