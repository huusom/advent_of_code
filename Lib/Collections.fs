module AdventOfCode.Lib.Collections

module Tree =

    type Tree<'T> =
        | Node of Tree<'T> * Tree<'T>
        | Leaf of 'T
        override x.ToString() =
            match x with
            | Node (l, r) -> sprintf "[%O,%O]" l r
            | Leaf v -> sprintf "%O" v

    type Path<'T> =
        | Top
        | Left of Path<'T> * Tree<'T>
        | Right of Path<'T> * Tree<'T>
        override x.ToString() =
            match x with
            | Top -> "T"
            | Left (p, t) -> sprintf "L(%O,%O)" p t
            | Right (p, t) -> sprintf "R(%O,%O)" p t

    type Zipper<'T> =
        | Zip of Tree<'T> * Path<'T>
        override x.ToString() =
            let (Zip (t, p)) = x in sprintf "%O [%O]" t p

    /// Navigates to the left sub-tree
    let left =
        function
        | Zip (Leaf _, _) -> failwith "cannot go left"
        | Zip (Node (l, r), p) -> Zip(l, Left(p, r))

    /// Navigates to the right sub-tree
    let right =
        function
        | Zip (Leaf _, _) -> failwith "cannot go right"
        | Zip (Node (l, r), p) -> Zip(r, Right(p, l))

    /// Gets the value at the current position
    let current =
        function
        | Zip (Leaf x, _) -> x
        | _ -> failwith "cannot get current"

    // Navigate to the parent node
    let up =
        function
        | Zip (l, Left (p, r))
        | Zip (r, Right (p, l)) -> Zip(Node(l, r), p)
        | Zip (_, Top) -> failwith "cannot go up"

    // Navigate to the root of the tree
    let rec top =
        function
        | Zip (_, Top) as t -> t
        | tz -> top (up tz)

    // Create tree with one item
    let init v = Zip(Leaf v, Top)

    // insert at loc
    let insert (Zip (_, p)) t = Zip(t, p)

    let get (Zip (t, _)) = t

    let rec depth =
        function
        | Top -> 0
        | Left (p, _) -> 1 + depth p
        | Right (p, _) -> 1 + depth p

    let rec tryFind pred =
        function
        | z when pred z -> Some z
        | Zip (Leaf _, _) -> None
        | z ->
            match tryFind pred (left z) with
            | Some v -> Some v
            | None -> tryFind pred (right z)

//module Grid = 
//    let width = Array2D.base1 
//    let height = Array2D.base2

//    let get grid (x,y) = Array2D.get grid x y
    
//    let set grid (x,y) v = 
//        Array2D.set grid x y v 
//        grid 

//    let clamp grid (x,y) = 
//        let x' = x |> max 0 |> min (width grid)
//        let y' = y |> max 0 |> min (height grid)
//        x', y'

