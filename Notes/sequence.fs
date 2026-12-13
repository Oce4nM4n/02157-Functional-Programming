// Evaluation Strategies

// call by value
//Argument first: (fun x -> x*x) (3+5) ⇝ (fun x -> x*x) 8 ⇝ 8*8 ⇝ 64.

// call by name
// (fun x -> x*x) (3+5) ⇝ (3+5)*(3+5) ⇝ 8*(3+5) ⇝ 8*8 ⇝ 64

// Lazy Evaluation, call by need ("best" strategy for termination
// , if it is possible to terminate it will terminate)
// (fun x -> x*x) (3+5) ⇝ x*x where x=3+5 ⇝ x*x where x=8 ⇝ 8*8 ⇝ 64

// Lazy eval also allows dealing with infinte structures

// we can diy implement using Lazy lists:
type Lali<'a> =
 | Ell
 | Cll of (unit -> 'a * Lali<'a>)

let rec from x = Cll (fun () -> (x,(from (n+1))) )

let rec take n ls =
 match (n,ls) with
 | (n,Ell) -> failwith "list too short"
 | (0,_) -> []
 | (n,Cll f) -> let (x,xs) = f()
                 x::(take (n-1) xs)

let nat = from 0



let rec filter p ls =
 match ls with
 | Ell -> Ell
 | Cll f -> let (x,xs) = f ()
            if p x then Cll (fun () -> (x,filter p xs))
			else filter p xs

let even = filter (fun x -> x%2=0) nat


// Sequences
let nat = Seq.initInfinite (fun n -> n)

// non terminating btw
let natList = Seq.toList nat

let nat = Seq.ofList natList

let sq = seq ['a' .. 'f']


// hello

Seq.delay (fun ()-> nat)

Seq.item 2 nat

// if seq = x::xs gives x
Seq.head nat

// if seq = x::xs. gives xs
Seq.tail sq

Seq.append nat nat

Seq.take 5 nat

Seq.filter (fun a -> a%2=0) nat

Seq.map (fun a -> a+2) nat
// if your function outputs a sequence, and you dont want a sequence of sequences use Seq.collect

Seq.collect (fun a -> (Seq.take a nat)) nat


// sieve

let sift a sq = Seq.filter (fun n -> n % a <> 0) sq

let rec sieve sq =
 Seq.delay (fun () ->
  let p = Seq.head sq
  Seq.append
   (seq [p])
   (sieve(sift p (Seq.tail sq))));;

let rec sieve sq =
 seq { let p = Seq.head sq
 yield p
 yield! sieve(sift p (Seq.tail sq)) }
