module AdventOfCode.``2021``.``18``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools
open AdventOfCode.Tools.Collections.Tree

let source = File.load 18


let rec create (hd :: tl) acc =
    match hd, tl, acc with
    | _, [], r :: l :: [] -> Node(l, r)
    | '[', tail, _ -> create tail acc
    | ']', tail, r :: l :: rest -> create tail (Node(l, r) :: rest)
    | ',', tail, _ -> create tail acc
    | n, tail, _ when n >= '0' && n <= '9' -> create tail (Leaf((int) n - 48) :: acc)
    | x -> failwith "unknown"

let parse input = create (Seq.toList input) []
let print t = sprintf "%O" t

let explodeable =
    function
    | Zip (Node (Leaf _, Leaf _), p) when (depth p) >= 4 -> true
    | _ -> false

let rec add_left v path =
    let rec update =
        function
        | Leaf l -> Leaf(l + v)
        | Node (l, r) -> Node(l, update r)

    match path with
    | Top -> Top
    | Left (p, t) -> Left(add_left v p, t)
    | Right (p, t) -> Right(p, update t)

let rec add_right v path =
    let rec update =
        function
        | Leaf r -> Leaf(r + v)
        | Node (l, r) -> Node(update l, r)

    match path with
    | Top -> Top
    | Right (p, t) -> Right(add_right v p, t)
    | Left (p, t) -> Left(p, update t)

let explode tree =
    match tryFind explodeable (Zip(tree, Top)) with
    | None -> None
    | Some z ->
        let (Zip (Node (Leaf l, Leaf r), _)) = z
        let (Zip (t, p)) = insert z (Leaf 0)
        let p' = p |> add_left l |> add_right r
        Zip(t, p') |> top |> get |> Some

let splitable =
    function
    | Zip (Leaf v, _) when v >= 10 -> true
    | _ -> false

let split tree =
    match tryFind splitable (Zip(tree, Top)) with
    | None -> None
    | Some z ->
        let (Zip (Leaf v, _)) = z

        insert z (Node(Leaf(v / 2), Leaf(v - v / 2)))
        |> top
        |> get
        |> Some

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
    | Node (l, r) ->  3 * (magnitude l) + 2 * (magnitude r)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Theory>]
    [<InlineData("[[[[[9,8],1],2],3],4]", "[[[[0,9],2],3],4]")>]
    [<InlineData("[7,[6,[5,[4,[3,2]]]]]", "[7,[6,[5,[7,0]]]]")>]
    [<InlineData("[[6,[5,[4,[3,2]]]],1]", "[[6,[5,[7,0]]],3]")>]
    [<InlineData("[[3,[2,[8,0]]],[9,[5,[4,[3,2]]]]]", "[[3,[2,[8,0]]],[9,[5,[7,0]]]]")>]
    let ``explode test`` (input, expected) =
        input
        |> parse
        |> explode
        |> Option.get
        |> print
        |> should equal expected


    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        source
        |> Seq.map parse
        |> Seq.reduce add
        |> magnitude
        |> should equal 4033   

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        source
        |> Seq.allPairs source
        |> Seq.filter (fun (a, b) -> a <> b)
        |> Seq.map (fun (a, b) -> (parse a), (parse b))
        |> Seq.collect
            (fun (a, b) ->
                seq {
                    add a b |> magnitude
                    add b a |> magnitude
                })
        |> Seq.max
        |> should equal 4864 
    
    
