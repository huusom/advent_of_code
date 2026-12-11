#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Tree

let rec create (hd :: tl) acc =
    match hd, tl, acc with
    | _, [], r :: l :: [] -> Node(l, r)
    | '[', tail, _ -> create tail acc
    | ']', tail, r :: l :: rest -> create tail (Node(l, r) :: rest)
    | ',', tail, _ -> create tail acc
    | n, tail, _ when n >= '0' && n <= '9' -> create tail (Leaf(int n - 48) :: acc)
    | _ -> failwith "unknown"

let parse input = create (Seq.toList input) []
let print t = sprintf "%O" t

let explodeable =
    function
    | Zip(Node(Leaf _, Leaf _), p) when depth p >= 4 -> true
    | _ -> false

let rec add_left v path =
    let rec update =
        function
        | Leaf l -> Leaf(l + v)
        | Node(l, r) -> Node(l, update r)

    match path with
    | Top -> Top
    | Left(p, t) -> Left(add_left v p, t)
    | Right(p, t) -> Right(p, update t)

let rec add_right v path =
    let rec update =
        function
        | Leaf r -> Leaf(r + v)
        | Node(l, r) -> Node(update l, r)

    match path with
    | Top -> Top
    | Right(p, t) -> Right(add_right v p, t)
    | Left(p, t) -> Left(p, update t)

let explode tree =
    match tryFind explodeable (Zip(tree, Top)) with
    | None -> None
    | Some z ->
        let (Zip(Node(Leaf l, Leaf r), _)) = z
        let (Zip(t, p)) = insert z (Leaf 0)
        let p' = p |> add_left l |> add_right r
        Zip(t, p') |> top |> get |> Some

let splitable =
    function
    | Zip(Leaf v, _) when v >= 10 -> true
    | _ -> false

let split tree =
    match tryFind splitable (Zip(tree, Top)) with
    | None -> None
    | Some z ->
        let (Zip(Leaf v, _)) = z
        insert z (Node(Leaf(v / 2), Leaf(v - v / 2))) |> top |> get |> Some

let rec reduce tree =
    match explode tree with
    | Some t -> reduce t
    | None ->
        match split tree with
        | Some t -> reduce t
        | None -> tree

let add a b = Node(a, b) |> reduce

let rec magnitude =
    function
    | Leaf v -> v
    | Node(l, r) -> 3 * (magnitude l) + 2 * (magnitude r)

// sanity: explode examples
for (input, expected) in
    [ "[[[[[9,8],1],2],3],4]", "[[[[0,9],2],3],4]"
      "[7,[6,[5,[4,[3,2]]]]]", "[7,[6,[5,[7,0]]]]"
      "[[6,[5,[4,[3,2]]]],1]", "[[6,[5,[7,0]]],3]"
      "[[3,[2,[8,0]]],[9,[5,[4,[3,2]]]]]", "[[3,[2,[8,0]]],[9,[5,[7,0]]]]" ] do
    match parse input |> explode with
    | Some t when print t = expected -> ()
    | other -> failwithf "explode %s -> %A" input other

// sanity: addition examples from the puzzle statement
let pair_sum =
    add (parse "[[[[4,3],4],4],[7,[[8,4],9]]]") (parse "[1,1]")

if print pair_sum <> "[[[[0,7],4],[[7,8],[6,0]]],[8,1]]" then
    failwithf "pair sum = %s" (print pair_sum)

let ex_sum =
    [ "[[[0,[5,8]],[[1,7],[9,6]]],[[4,[1,2]],[[1,4],2]]]"
      "[[[5,[2,8]],4],[5,[[9,9],0]]]"
      "[6,[[[6,2],[5,6]],[[7,6],[4,7]]]]"
      "[[[6,[0,7]],[0,9]],[4,[9,[9,0]]]]"
      "[[[7,[6,4]],[3,[1,3]]],[[[5,5],1],9]]"
      "[[6,[[7,3],[3,2]]],[[[3,8],[5,7]],4]]"
      "[[[[5,4],[7,7]],8],[[8,3],8]]"
      "[[9,3],[[9,9],[6,[4,9]]]]"
      "[[2,[[7,7],7]],[[5,8],[[9,3],[0,2]]]]"
      "[[[[5,2],5],[8,[3,7]]],[[5,[7,5]],[4,4]]]" ]
    |> List.map parse
    |> List.reduce add

if magnitude ex_sum <> 4140 then
    failwithf "example sum magnitude = %i (%s)" (magnitude ex_sum) (print ex_sum)

// sanity: part 2 example answer is 3993
let ex_lines =
    [ "[[[0,[5,8]],[[1,7],[9,6]]],[[4,[1,2]],[[1,4],2]]]"
      "[[[5,[2,8]],4],[5,[[9,9],0]]]"
      "[6,[[[6,2],[5,6]],[[7,6],[4,7]]]]"
      "[[[6,[0,7]],[0,9]],[4,[9,[9,0]]]]"
      "[[[7,[6,4]],[3,[1,3]]],[[[5,5],1],9]]"
      "[[6,[[7,3],[3,2]]],[[[3,8],[5,7]],4]]"
      "[[[[5,4],[7,7]],8],[[8,3],8]]"
      "[[9,3],[[9,9],[6,[4,9]]]]"
      "[[2,[[7,7],7]],[[5,8],[[9,3],[0,2]]]]"
      "[[[[5,2],5],[8,[3,7]]],[[5,[7,5]],[4,4]]]" ]

if
    ex_lines
    |> Seq.allPairs ex_lines
    |> Seq.filter (fun (a, b) -> a <> b)
    |> Seq.map (fun (a, b) -> add (parse a) (parse b) |> magnitude)
    |> Seq.max
    <> 3993
then
    failwith "example part 2 wrong"

// 2021/18 [1]: 4033
source |> Seq.map parse |> Seq.reduce add |> magnitude |> References.show date 1

// 2021/18 [2]: 4864
source
|> Seq.allPairs source
|> Seq.filter (fun (a, b) -> a <> b)
|> Seq.map (fun (a, b) -> parse a, parse b)
|> Seq.collect (fun (a, b) ->
    seq {
        add a b |> magnitude
        add b a |> magnitude
    })
|> Seq.max
|> References.show date 2
