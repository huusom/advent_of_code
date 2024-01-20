module AdventOfCode.``2016``.``01``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let parse =
    function
    | Rx "L(\d+)" [ a ] -> -1, (int a)
    | Rx "R(\d+)" [ a ] -> 1, (int a)
    | x -> huh x

let source =
    File.text 1
    |> Text.splitOn  ','
    |> Seq.map (Text.trim >> parse)

let next (h, (x, y)) (d, s) =
    match (h + d + 4) % 4 with
    | 0 -> 0, (x, y + s)
    | 1 -> 1, (x + s, y)
    | 2 -> 2, (x, y - s)
    | _ -> 3, (x - s, y)

let add (a, b) = (abs a) + (abs b)

let steps state t =
    let n = next state t
    (snd n), n

let route ((x, y), (x', y')) =
    match (x' - x), (y' - y) with
    | 0, dy ->
        [ for j in y .. (sign dy) .. y' do
              (x, j) ]
    | dx, 0 ->
        [ for i in x .. (sign dx) .. x' do
              (i, y) ]
    | x -> huh x
    |> List.tail

let rec find set =
    function
    | [] -> None
    | hd :: _ when Set.contains hd set -> Some hd
    | hd :: tl -> find (Set.add hd set) tl

let path source =
    source
    |> Seq.mapFold steps (0, (0, 0))
    |> fst
    |> fun s ->
        seq {
            yield (0, 0)
            yield! s
        }
    |> Seq.pairwise
    |> Seq.map route
    |> Seq.concat
    |> Seq.toList
    |> find (Set.ofList [ 0, 0 ])

type Test(output: Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.fold next (0, (0, 0))
        |> snd
        |> add
        |> should equal 181

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source
        |> path
        |> Option.map add
        |> should equal (Some 140)
