let cat = "jeff"
let age = 10

let cat2="jeff"
let age2=11

let addAge a b = a + b

let newage = addAge age age2


let rec power(x,n) =
 if (n=0) then 1
 else x*power(x,n-1)

let rec power(x,n) =
 match n with
  | 0 -> 1
  | _ -> x*power(x,n-1)


let rec power x n =
 match n with
 | 0 -> 1
 | _ -> x * (power x (n-1))

let pow2 = power 2

let eight = pow2 3

let cube = fun x -> power x 3
let square x = power x 2
