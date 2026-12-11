module Tree

type Tree =
    | Leaf of int
    | Node of Tree * Tree

    override this.ToString() =
        match this with
        | Leaf v -> string v
        | Node(l, r) -> sprintf "[%O,%O]" l r

type Path =
    | Top
    | Left of Path * Tree // moved into left child; Tree is the right sibling
    | Right of Path * Tree // moved into right child; Tree is the left sibling

type Zip =
    | Zip of Tree * Path

let rec depth =
    function
    | Top -> 0
    | Left(p, _)
    | Right(p, _) -> 1 + depth p

let get (Zip(t, _)) = t

let rec top (Zip(t, p)) =
    match p with
    | Top -> Zip(t, Top)
    | Left(p', r) -> top (Zip(Node(t, r), p'))
    | Right(p', l) -> top (Zip(Node(l, t), p'))

let insert (Zip(_, p)) (t: Tree) = Zip(t, p)

let rec tryFind pred z =
    if pred z then
        Some z
    else
        match z with
        | Zip(Leaf _, _) -> None
        | Zip(Node(l, r), p) ->
            match tryFind pred (Zip(l, Left(p, r))) with
            | Some _ as found -> found
            | None -> tryFind pred (Zip(r, Right(p, l)))
