type Poly = int list

let rec mulC c pol =
 match pol with
 |[] -> []
 |p::ps -> (c*p)::(mulC c ps)

mulC 2 [1;3;6]


let rec mulX pol =
 match pol with
 | [] -> [0]
 | p::ps -> 0::pol

mulX []
mulX [1;3;0;6]

let rec AddP p1 p2 =
 match (p1,p2) with
 | (_,[]) -> p1
 | ([],_) -> p2
 | (x::xs ,y::ys) -> (x+y)::(AddP xs ys)

AddP [0;1;2;3] [1;3;3;4;4]


let rec mul p1 p2 =
 match (p1,p2) with
 | ([],_) -> [0]
 | (_,[]) -> [0]
 | ([0],_) -> [0]
 | (_,[0]) -> [0]
 | (x::xs,y::ys) -> AddP (mulC x p2) (mulX (mul xs p2))

mul [2;3;0;1] [1;2;3]



