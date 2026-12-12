let rec F n =
 match n with
 | 0 -> 0
 | 1 -> 1
 | _ -> (F (n-1)) + (F (n-2))


let rec pow x n =
 match n with
 | 0 -> 1
 | _ -> x* (pow x (n-1))


let rec multiplicity x xs =
 match xs with
 | [] -> 0
 | a::xt -> if (a=x) then 1 + multiplicity x xt
            else multiplicity x xt

let rec insert x ys =
 match ys with
 | [] -> x::[]
 | y::yt ->
  if (y=x) then y::x::yt
  else
   if (x>y) then y::(insert x yt)
   else x::y::yt

let rec length xs =
 match xs with
 | [] -> 0
 | x::xt -> 1 + length xt

let rec reverse xs =
 let rec helper ys acc =
  match ys with
  | [] -> acc
  | x::xt -> helper xt (x::acc)

 match xs with
 | [] -> []
 | x::xt -> helper xs []

let rec split n xs =
 let rec helper n xs ys =
  match (n, xs) with
  | (_,[]) -> ([],[])
  | (0,_) -> ((reverse ys),xs)
  | (_, x::xt) -> helper (n-1) xt (x::ys)

 match (n,xs) with
 | (_,[]) -> ([],[])
 | (0,_) -> ([],xs)
 | (_,x::xt) -> helper (n) xs []

split 3 [1;2;3;4;5]

reverse [1;2;3;4;5]


let rec merge xs ys =
 match (xs,ys) with
 | ([],_) -> ys
 | (_, []) -> xs
 | (x::xt,_) -> merge xt (insert x ys)


let rec mergesort xs =
 match xs with
 | [] -> []
 | x::[] -> x::[]
 | xs -> (
  let l = (length xs) / 2
  let (front,latter) = split l xs
  merge (mergesort front) (mergesort latter))


mergesort [3;2;5;7]
