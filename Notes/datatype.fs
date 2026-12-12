//string

let name = "nameth"


//int

let age = 100


// bool
let exists =true
let dead = false
let known = true

let alive = exists && dead
let recognized = exists || known


// lists (must have same type)

let emptyList = []

[1;2;3] // int list

4::[3;2;1]

2::1::[]

let rec sumList xs =
 match xs with
 | [] -> 0
 | head::tail -> head + sumList tail

let rec removeEl xs x =
 match xs with
 | [] -> []
 | head::tail -> if (x=head) then removeEl tail x
                 else head::(removeEl tail x)

let rec removeEl xs x =
 match xs with
 | [] -> []
 | head::tail when x=head-> removeEl tail x
 | head::tail -> head::(removeEl tail x)

 //

let rec isPrefix xs ys =
 match xs with
 | [] -> true
 | x::xtail ->
  match ys with
  | [] -> failwith "List2 is longer than list 1"
  | y::ytail -> if (x=y) then isPrefix xtail ytail else false

let rec isPrefix2 xs ys =
 match (xs,ys) with
 | ([],_) -> true
 | (_,[]) -> failwith "List 2 is longer than list 1"
 | (x::xt, y::yt) -> if x=y then isPrefix2 xt yt else false

// x=y && isPrefix xtail ytai


//List.unzip([(x0, y0);(x1, y1); . . . ;(xn−1, yn−1)]
//= ([x0;x1; . . . ;xn−1],[y0;y1; . . . ;yn−1])

let square x = x * x
List.map square [1;2;3]

List.filter (fun x -> x%2 = 0) [1;2;3;4]

let total = List.fold (fun acc x -> acc + x) 0 [1; 2; 3] // 6

List.foldBack (fun acc x -> acc + x) 0 [1;2;3]

// List.fold (fun acc 'a -> acc) acc ('a list)
// evt gives acc

// fold applies to first element first and then continues
// foldBack applies to last element and then continues

List.tryFind (fun x -> x=2) [1;3;4;2]

List.forall (fun x -> (x%2)=0)  [1;2;3;4]
// ('a -> bool) -> 'a list -> bool
// if func is true for all list then true

List.exists (fun x -> (x%2)=0) [1;2;3;4]
// ('a -> bool) -> 'a list -> bool
// if func true for any in 'alist then true


// tuples
// collections of types, do not have to be the same type

(true,10)

// Equality is defined componentwise (all components have to equal the component in same pos)

//ordering is defined lexicographically

let truth,num = (true,10)

let f x =
 match x with
 | (y,z) when y=z -> 1
 | (y,z) -> y*z



// Polymorphic types might have restrictions (typically also found in functions)
//when ’a : comparison
//when ’b : equality




// Disjoint Union

type Shape =
 | Circle of float
 | Square of float
 | Rectangle of float*float
 //| Triangle of float*float*float

Circle 2.0
Square 2.0
Rectangle(2.0,2.0)
//Triangle(1.0,2.0,3.0)

// are all shapes

let area =
 function
  | Circle r -> System.Math.PI * r * r
  | Square r -> r*r
  | Rectangle(a,b) -> a*b


// option type

//type ’a option = None | Some of ’a



// Sets
let numbers = set [1;2;1;3]
let numbers2 = set [1;2;3]

numbers=numbers2 //true

Set.empty
let newset=Set.add 4 numbers2
let newset=Set.union numbers numbers2
let newset=Set.intersect numbers numbers2
let newset=Set.difference numbers numbers2
let newset=Set.contains 1 numbers
let newset=Set.toList numbers
let newset = Set.remove 1 numbers
let minel = Set.minElement

Set.filter (fun x-> x%2=0) numbers
Set.exists (fun x-> x%2=0) numbers
Set.forall (fun x-> x%2=0) numbers
Set.fold (fun acc x -> acc+x) 0 numbers






// Maps!
// going from keys to values

let mymap=Map.ofList [("key","value"), ("key2","value2")]
// (a*b) list -> Map <a,b>

Map.add "key3" "value3" mymap
// 'a -> 'b -> Map<'a,'b> -> Map<'a,'b>

Map.find "key" mymap
// 'a -> Map<'a,'b> -> 'b else fail

Map.tryFind "key" mymap
// 'a -> Map<'a,'b> -> 'b option

Map.foldBack (fun key val acc -> acc+1(*newacc*)) mymap 0
// ('a->'b->'c->'c) -> Map<'a,'b> -> 'c -> 'c
