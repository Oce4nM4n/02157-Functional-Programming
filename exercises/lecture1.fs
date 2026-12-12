let rec f n =
 match n with
 | 1 -> 1
 | _ -> n + (f (n-1))

f 2


let rec sum m n =
 match (m,n) with
 | (_,0) -> m
 | (_,_) -> m + n + (sum m (n-1))


let rec binom n k =
 match (n,k) with
 | (0,_) -> 1
 | (n,0) ->1
 | (n,k) -> if (n=k) then 1 else (binom (n-1) k) + (binom (n-1) (k-1))




// List

let rec memberOf x ys =
 match ys with
 | [] -> false
 | y::yt -> if (x=y) then true else memberOf x yt

let rec insert x ys =
 match ys with
 | [] -> x::[]
 | y::yt ->
  if (y=x) then y::x::yt
  else
   if (x>y) then y::(insert x yt)
   else x::y::yt
   //x>y

insert 5 [1;3;4]


let rec sort xs =
 match xs with
 | [] -> []
 | x::xt -> insert x (sort xt)

sort [1;4;6;2]
