// signature = interface specifications
// implementation =declarations of interface specifications


// vector signature
module Vector

[<Sealed>]
type vector =
 static member ( + ) : vector * vector -> vector
 static member ( * ) : double * vector -> vector
 static member ( * ) : vector * vector -> double

val make : double * double -> vector
val coord: vector -> double * double
val norm : vector -> double
val add : Vector * Vector -> Vector
val dotprod : Vector * Vector -> double
val scale : double * Vector -> Vector






//Vector implementation
module Vector
type Vector =
 | V of (double*double)
 override p.ToString() =
  match p with V (a1,a2) -> "("+(string a1)+","+(string a2)+")"

 static member (+) (V(x1,y1),V(x2,y2)) = V(x1+x2,y1+y2)
 static member (*) (a, V(x,y)) = V(a*x,a*y)
 static member (*) (V(x1,y1),V(x2,y2)) = x1*x2 + y1*y2


let add (V (a1,a2),V (b1,b2)) = V(a1+b1,a2+b2)
let dotprod (V (a1,a2),V (b1,b2)) = a1*b1+a2*b2
let scale (c,(V (a1,a2))) = V (c*a1,c*a2)
let coord (V (a1,a2)) = (a1,a2)
let norm v = sqrt (dotprod (v,v))
let make (a1,a2) = V (a1,a2)

Type augmentation – implementation and use
module Vector
type vector =
| V of double * double

let make (x,y) = V(x,y)
let coord (V(x,y)) = (x,y)
let norm (V(x,y)) = sqrt(x*x + y*y



// using in program
open Vector
[<EntryPoint>]
let main argv =
 let v1 = make (3.0,2.0)
 let v2 = make (1.0,-1.0)
 printfn "v1=%s v2=%s" (string v1) (string v2)
 printfn "v1+v2=%s" (string (add (v1,v2)))
 printfn "v1*v2=%s" (string (dotprod (v1,v2)))
 0 // return an integer exit code
