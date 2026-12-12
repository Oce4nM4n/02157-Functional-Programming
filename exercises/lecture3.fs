// sumer 2015 task 2
let rec mixmap f xs ys =
 match (xs,ys) with
 | ([],[]) -> []
 | ([],_) -> failwith "not enough inputs for funciotn"
 | (_,[]) -> failwith "not enough inpus for funciotn"
 | (x::xt,y::yt) -> (f x y)::(mixmap f xt yt)

mixmap (fun x y-> x+y) [1;2;3] [4;6;5]
// ('a -> 'b -> 'c) -> 'a list -> 'b list -> 'c list

let unmixmap f g xy =
 let rec helper f g xy acc =
  match xy with
  | [] -> acc
  | (x,y)::tail ->
   match acc with
   | (a,b) -> helper f g tail (a@[f x], b@[g y])

 helper f g xy ([],[])

unmixmap (fun x -> x+1) (fun y -> y-1) [(1,2);(2,3);(3,3)]

// ('a -> 'b) -> ('c -> 'd) -> ('a * 'c) list -> 'b list * 'd list



// Airport Luggage System
type Lid = string
type Flight = string
type Airport = string
type Route = (Flight * Airport) list
type LuggageCatalogue = (Lid * Route) list


findRoute: Lid -> LuggageCatalogue -> Route list

let rec findRoute (id:Lid) (cat:LuggageCatalogue) : Route list =
 match cat with
 | [] -> []
 | (a,b)::tail when a=id -> b::(findRoute id tail)
 | (a,b)::tail -> findRoute id tail

// alternatively

let findRoute id cat = List.map (fun (a,b) -> b) (List.filter (fun (a,b) -> if a=id then true else false) cat)


//
inRoute: Flight -> Route -> bool

let rec inRoute fl rt =
 match rt with
 | [] -> false
 | (f,_)::tail when f=fl -> true
 | _::tail -> inRoute fl tail

let withFlight f lc = List.filter (fun (a,b) -> if (inRoute f b) then true else false) lc;;



type ArrivalCatalogue = (Airport * Lid list) list

//insertLA lid ap ac takes an arrival catalogue ac and returns a new arrival
//catalogue that is augmented by the fact that luggage lid will arrive at airport
//ap. Note that you have to handle both the case that airport ap does not yet
//occur in the given ac, and the case that it does.

let rec insertLa (lid:Lid) (airport:Airport) (cat:ArrivalCatalogue) : ArrivalCatalogue =
 match cat with
 | [] -> (airport,[lid])::[] // does not exist yet
 | (a,ll)::rest -> if a = airport then (a,(lid::ll))::rest
                                  else (a,ll)::(insertLa lid airport rest)


// extend: Lid*Route -> ArrivalCatalogue -> ArrivalCalalogu
let extend lr ac =
 match lr with
 | (_,[]) -> ac
 | (lid, rt) ->
  match rt with
  | (fl,ap)::rest -> insertLa lid ap ac

//toArrivalCatalogue: LuggageCatalogue -> ArrivalCatalogu

let toArrivalCatalogue lc =
 let rec helper lc acc =
  match lc with
  | [] -> acc
  | (lid,rt)::rest -> extend (lid,rt) acc
 helper lc []

let toArrivalCatalogue lc = List.fold (fun acc (a,b)-> extend (a,b) acc) [] lc
