// rather than making many stacks, then evaluating smallest and then go backwards
// instead we accumulate as we go through the recursion

// e.g. in factorial
// rather than
let rec fact n =
 match n with
 | 0 -> 0
 | 1 -> 1
 | _ -> n*(fact n-1)

// this would evaluate to
// n*n-1*n-2*....*1
// then we have to compute everything, and imagine if we do list addition .... expensive

// instead using tail recursion

let fact n=
 let rec helper n acc =
  match n with
  | 0 -> acc
  | _ -> helper (n-1) (n*acc)
 helper n 1


// also with power x n
let power x n =
 let rec helper x n acc =
  match n with
  | 0 -> acc
  | _ -> helper x (n-1) (n*acc)

 helper x n 1

// a more efficient version
let powerE x n =
 let rec helper x n acc =
  match n with
  | 0 -> acc
  | n when n%2=0 -> helper (x*x) (n/2) acc
  | n -> helper x (n-1) (n*acc)

 helper x n 1


// also for reversing lists
let rec rev ls =
 match ls with
 | [] -> []
 | x::xs -> (rev xs) @ [x]

let revE ls =
 let rec helper ls acc =
  match ls with
  | [] -> acc
  | x::xs -> helper xs (x::acc)
 helper ls []


// This is not always possible, especially if you need to "branch"
// and consider multiple things independently and then evaluate

// Does not need an accumulator, just means after you do a recursive call, you don't use the value
// to perform more computations, you just output it
