let weight rho s = rho * s **3.0

let waterWeight = weight 1000.0

let mass = waterWeight 10.0



let f x = x**2.0 + 2.0*x + 3.0
let g x = x**3.0 + 1.0

let h = f << g

// h(x) = f(g(x))

// << is an infix operator
// tldr special function f x y, which can be called as x f y
// this just pipes output of y into input of x:
// (('a -> 'b) -> ('c -> 'a) -> 'c -> 'b)

// same as doing:
// let (+<<) f g x = f(g x);;
//let h2 = f +<< g


// List Append

[1;2;3]@[4;5;6]

//could be defined as(but is inbuilt):
let rec (@) xs ys =
 match xs with
 | [] -> ys
 | x::xtail -> x::(xtail @ ys);;


// Equality (when comparing same type) is defined structurally

[[1;2]; [3;4;5]] = [[1..2]; [3..5]]; //true

// tldr, we dont care about what it actually looks like, but can we represent like the other
// without changing it structurally


// Comparison is *Typically* defined using lexicographical ordering, e.g.

[1,3,4,5,10] < [1,4] // true since 3<4
