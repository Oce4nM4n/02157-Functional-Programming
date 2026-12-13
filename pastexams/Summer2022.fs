type Book = string
type Shelf = Book list // ordered alphabetically
type Date = int
type Name = string
type Loan = Book * Name * Date

let sh0 = ["Introduction to meta-mathematics";
 "To mock a mockingbird";
 "What is the name of this book"];;

let ls0 = [("Communication and concurrency", "Bob", 4);
 ("Programming in Haskell", "Paul", 2);
 ("Communicating Sequential processes", "Mary", 7);
 ("Elements of the theory of computation", "Dick", 1)]

// onShelf: Book -> Shelf -> bool
let rec onshelf book shelf =
 match shelf with
 | [] -> false
 | x::xs -> if x=book then true else onshelf book xs

// test: onshelf "To mock a mockingbird" sh0

let rec toShelf book shelf =
 match shelf with
 | [] -> [book]
 | x::xs -> if x<book then x::(toShelf book xs)
            else book::x::xs

// test: toShelf "Tz" sh0

let rec fromShelf book shelf =
 match shelf with
 | [] -> None
 | x::xs -> if x = book then Some xs
            else
			 match fromShelf book xs with
			 | None -> None
			 | Some bs -> Some (x::bs)

// test: fromShelf "Introduction to meta-mathematics" sh0

let addLoan (book:Book) (name:Name) (date:int) ls : Loan list=
 match ls with
 | [] -> (book,name,date)::[]
 | _ -> (book,name,date)::ls

// test: let ls1 = addLoan "hello" "urmom" 2 ls0

let rec removeLoan (book: Book ) (name:Name) ls : Loan list =
 match ls with
 | [] -> []
 | x::xs -> let b,n,d = x
            if (book=b && name=n) then xs
			else x::(removeLoan book name xs)


//removeLoan "hello" "urmom" ls1
//removeLoan "hello" "urmom" ls0


let rec reminders date ls =
 match ls with
 | [] -> []
 | x::xs ->
  let b,n,d = x
  if d<date then (n,b)::(reminders date xs)
  else (reminders date xs)

// test : reminders 4 ls0


let rec toLetters nbls =
 match nbls with
 | [] -> []
 | nb::xs ->
  let n,b = nb
  ("Dear " + n + "!\nPlease return \"" + b + "\".\nRegards Robin")::(toLetters xs)

// test: toLetters (reminders 4 ls0)

let toLetters nbls =
 List.map (fun (n,b) -> ("Dear " + n + "!\nPlease return \"" + b + "\".\nRegards Robin")) nbls

// test: toLetters (reminders 4 ls0)

let reminders date ls = List.foldBack (fun (b,n,d) acc -> if d<date then (n,b)::acc else acc) ls []

// test: reminders 4 ls0

let rec skipWhile p = function
| x::xs when p x -> skipWhile p xs
| xs -> xs;;

let rec takeWhile p = function
| x::xs when p x -> x::takeWhile p xs
| _ -> [];;

// takeWhile
// we say p is of type a the output of the function is of type b
// takeWhile has type a -> b
// b is a anonymous function, so we can say it has type c->d
// looking at the first match, its matching to a list so we can infer that c is of type e list
// looking at the second branch we see a list being outputted so we can say that d is of type f list
// So far we have (a->b) = a -> (c->d) = a-> ( elist -> dlist)
// in the first branch of the match statement we see the condition when p x. this means p x
// takes in x which is type e and returns a boolean
// (e-> bool) -> (elist -> dlist)
// still on the first branch but after the pattern matching we see x::(takeWhile p xs)
// we know takewhile p has type (e list -> dlist) so takeWhile p xs has type dlist.
// and since x is being connsed to a dlist, it must be of same type so e =d
// so
// (e -> bool ) -> elist -> elist
// we replace e with 'a and now we have shown that takeWhile has type
// ('a -> bool) -> 'a list -> 'a list



let diff5 n = n<>5

//skipWhile diff5 [2;6;5;1;5;6]
// TODO: LEARN THIS NOTATION
// (imagine the following ='s are squiggly arrows)
// = skipWhile diff5 [6;5;1;5;6]
// = skipWhile diff5 [5;1;5;6]
// = [5;1;5;6]


// so takeWhile takes in a condition
// takeWhile gives a list until some condition about the elements given by p x is true
// when it becomes false then it terminates and gives the list of elements until p x was false once (not including term where p x is false)

// skipWhile takes in a condition of form p x
// it does not return the elments where the condition is true
// returns the rest of the list as soon as p x is false once


// takeWhile is tail recursive, you keep accumulating the terms where p x is true
// when p x is false then you return the accumulator (optionally reversing to maintain same order as initially)

let takeWhile p =
 let rec helper p acc ls =
  match ls with
  | [] -> List.rev acc
  | x::xs when p x -> helper p (x::acc) xs
  | _ -> List.rev acc

 function
 | ls -> helper p [] ls

// skipWhile can be tail recursive, while p x is false the initial accumulator ([]) is kept
// when p x is true then the value of p x is connsed to the accumulator and when the list is empty
// acc is returned

let skipWhile p =
 let rec helper p acc ls =
  match ls with
  | [] -> List.rev acc
  | x::xs when p x -> helper p acc xs
  | x::xs -> helper p (x::acc) xs

 function
 | ls -> helper p [] ls


//

let rec flip (sq: seq<'a * 'b>) : seq<'b * 'a> =
    if Seq.isEmpty sq then
        Seq.empty
    else
        let (a,b) = Seq.head sq
        Seq.append
            (Seq.ofList [(b,a)])
            (Seq.delay (fun () -> flip (Seq.tail sq)))

// alternatively
let flip sq = Seq.map (fun (a,b)-> (b,a)) sq


//
let nat = Seq.initInfinite (fun n -> n + 1)
let negNat = Seq.initInfinite (fun n -> -n)
let Z = Seq.append negNat nat

let dia n = if (n=0) then (Seq.singleton (0,0)) else (Seq.map (fun a -> (a, (n-a))) (seq [0..n]))

//first quadrant
let allCoordinates =
 Seq.collect (fun a -> if a%2=0 then dia a else flip (dia a)) (Seq.initInfinite id)

let allPlane =
 seq {
	yield! allCoordinates
	yield! (Seq.map (fun (a,b)-> (-a,b)) allCoordinates)
	yield! (Seq.map (fun (a,b)-> (a,-b)) allCoordinates)
	yield! (Seq.map (fun (a,b)-> (-a,-b)) allCoordinates)
 }


//



type T = Leaf of char | Branch of T*T


let rec toList tree : char List=
 match tree with
 | Leaf c -> [c]
 | Branch (a,b) -> (toList a)@(toList b)


// test: let trez = Branch (Branch (Leaf 'c', Leaf 'b'), Leaf 'a')
// test: toList trez;

let legal tree =
 let trez = toList tree
 let noDuplicates = Set.toList (Set.ofList trez)
 if ((List.length trez) >= 2) && ((List.length trez) = (List.length noDuplicates)) then true
 else false

// legal trez = true
// let trez2 = Branch (Branch (Leaf 'c', Leaf 'b'), Leaf 'c')
// legal trez2 = false



type Dir = | L // go left
           | R // go right

type Code = Dir list
type CodingTable = Map<char, Code>


// encode: CodingTable -> char list -> Code
let rec encode cT cls : Dir list=
 match cls with
 | [] -> []
 | x::xs ->
  match Map.tryFind x cT with
  | None -> failwith "Coding table does not contain this character"
  | Some dir -> dir@(encode cT xs)

let rec ofT tree =
 let mergeMap m1 m2 =
  let a = Map.toList m1
  let b = Map.toList m2
  Map (a@b)

 let rec helper tree acc=
  match tree with
  | Leaf c -> Map [(c,acc)]
  | Branch (a,b) -> mergeMap (helper a (acc@[L])) (helper b (acc@[R]))

 helper tree []

// test: ofT trez = a:Right, c:LL b: LR


// My solution when forgetting to read question.......

let decode tree (code:Dir list) =
 let rec decodeChar tree (code: Dir list) = // tree -> Dir List -> Option (char)
  match (tree,code) with
  | (Leaf c, []) -> Some c
  | (Leaf c, _) -> failwith "tree is not deep enough"
  | ((Branch (a,b)), x::xs) -> if x = R then decodeChar b xs else decodeChar a xs
  | _,_ -> None

 // tree -> dir list -> if Some a then a::(decode tree rest) else
 let rec helper tree (code:Dir list) (acc:Dir list) =
  match code with
  | [] -> []
  | x::xs -> match decodeChar tree (acc@[x]) with
             | None -> helper tree xs (acc@[x])
			 | Some a -> a::(helper tree xs [])

 helper tree code []

// decode trez [L;R;R;L;L] = bac


// solution after reading solution

let firstCharOf tree code =
 let rec helper tree code acc =
  match tree with
  | Leaf a -> (a,code)
  | Branch (a,b) -> match code with
                    | x::xs -> if x=L then helper a xs (acc@[x])
					           else helper b xs (acc@[x])
					| _ -> failwith "Did not find enough character in this code"

 helper tree code []

let rec decode tree code =
 match code with
 | [] -> []
 | x::xs ->
  let c,b = firstCharOf tree code
  c::(decode tree b)
