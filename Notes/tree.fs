type Tree =
 | Lf
 | Br of Tree*int*Tree

//type Tree<’a> = | Lf | Br of Tree<’a> * ’a * Tree<’a>;

// many branches:
// type ListTree<’a> = Node of ’a * (ListTree<’a> list


type Fexpr =
 | Const of float
 | X
 | Add of Fexpr*Fexpr
 | Sub of Fexpr*Fexpr
 | Mul of Fexpr*Fexpr
 | Div of Fexpr*Fexpr

let rec compute x expr=
 match expr with
 | Const a -> a
 | X -> x
 | Add (a,b) -> (compute x a) + (compute x b)
 | Sub (a,b) -> (compute x a) - (compute x b)
 | Mul (a,b) -> (compute x a) * (compute x b)
 | Div (a,b) -> (compute x a) / (compute x b)


// mutually recursive types
type FileSys = Element list
and Element =
 | File of string
 | Dir of string * FileSys
