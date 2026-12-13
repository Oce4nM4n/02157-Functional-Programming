// may 2022 problem 3 + show that rational numbers are countable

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

let dia n = if n=0 then Seq.singleton (0,0) else
 Seq.map (fun a -> (a, (n-a))) (seq [0..n])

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

let nonZero = Seq.filter (fun (a,b) -> b<>0) allCoordinates

let rational = Seq.map (fun (a,b) -> a/b) allCoordinates


// Collatz
let collatz n =
 Seq.initInfinite (fun a ->
  if a = 0 then n
  else
   if
  )

let rec collatz n =
 Seq.initInfinite (fun a ->
  if a = 0 then n
  else
   let b = (Seq.item (a-1) (collatz n))
   if b%2=0 then b/2
   else (3*b)+1
 )

let collatzSeq = Seq.initInfinite (fun a -> collatz (a+1))

let stoppingTime sq = (Seq.findIndex (fun a -> a=1) sq) //+1 maybe?
