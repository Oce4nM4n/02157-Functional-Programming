type Expr =
 | C of int
 | V of string
 | Add of Expr*Expr
 | Sub of Expr*Expr
 | Minus of Expr
 | Abs of Expr

type Environment = Map<string,int>

let env = Map.ofList [("x",3);("y",-3)]
let example = Add(Abs(Minus(C 7)), Sub(V "x", Minus(Add(C 2, V "y"))))

let rec sem env expr =
 match expr with
 | C a -> a
 | V a -> match (Map.tryFind a env) with
          | None -> failwith "Variable not found"
		  | Some a -> a
 | Add (a,b) -> (sem env a) + (sem env b)
 | Sub (a,b) -> (sem env a) - (sem env b)
 | Minus a -> - (sem env a)
 | Abs a -> match a with
            | Minus b -> sem env b
			| b -> sem env b

sem env example



///


type Instruction =
 | ADD
 | SUB
 | SIGN
 | ABS
 | PUSH of int

type Stack = int list

let rec intpInstr instr stack =
 match stack with
 | [] -> match instr with
         | PUSH a -> [a]
		 | _ -> failwith "cannot perform this operation on empty stack"
 | a::[] -> match instr with
            | SIGN -> (-a)::[]
			| ABS -> if (a>0) then (- a)::[] else stack
			| PUSH c -> c::a::[]
 | a::b::rest ->
  match instr with
  | ADD -> (a+b)::rest
  | SUB -> (a-b)::rest
  | SIGN -> (-a)::b::rest
  | ABS -> if (a>0) then (- a)::b::rest else stack
  | PUSH c -> c::stack

// alternatively:
let rec intpInstr ins sta =
 match (ins,sta) with
 | (PUSH a, list) -> a::list
 | (ADD, a :: b :: tail) -> (a+b)::tail
 | (SUB, a :: b :: tail) -> (b-a)::tail
 | (SIGN, a::tail) -> (-a)::tail
 | (ABS, a::tail) -> (max a (-a))::tail
 | _ -> failwith "error occured"


// lecture 8

let exec instrls =
 let helper ls acc =
  match ls with
  | [] -> acc
  | instr::rest -> helper rest (intpInstr instr acc)

 helper instrls []

let rec compile env expr =
 let rec helper env expr acc =
  match expr with
  | C a -> (PUSH a)::acc
  | V a -> (PUSH (Map.find a env))::acc
  | Add (a,b) -> (compile env a)@(compile env b)@[ADD] @acc
  | Sub (a,b) -> (compile env a)@(compile env b)@[SUB]@acc
  | Minus a -> (compile env a)@[SIGN]@acc
  | Abs a -> (compile env a)@[ABS]@acc
 helper env expr []

let rec red expr =
 match expr with
 | Add (C a, C b) -> C (a+b)
 | Add (e, C 0) -> e
 | Add (C 0, e) -> e
 | Sub (C a, C b) -> C (a-b)
 | Sub (e, C 0) -> e
 | Sub (C 0, e) -> Minus e
 | Minus (C i) -> C (-i)
 | Minus (Minus e) -> e
 | Abs (C i) -> C (abs(i))
 | Abs (Minus e) -> Abs e
 | Abs (Abs e) -> Abs e
