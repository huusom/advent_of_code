module AdventOfCode.``2024``.``07``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open FSharp.Collections.ParallelSeq

let rec calc f (sums: list<int64>) elements =
    match elements with
    | [] -> sums
    | hd :: tl -> calc f (List.collect (f hd) sums) tl

let filter f (items: int64 list) =
    calc f [ items[1] ] items[2..] |> List.contains items[0]

let parse (input: string seq) =
    input
    |> Seq.map (fun s -> s.Split([| ':'; ' ' |], System.StringSplitOptions.RemoveEmptyEntries))
    |> Seq.map (Array.map (int64) >> List.ofArray)
    |> Seq.toList

type Test(output: Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let explode a b = [ a + b; a * b ]

        File.load 7
        |> parse
        |> PSeq.filter (filter explode)
        |> PSeq.sumBy List.head
        |> should equal 3245122495150L


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let explode a b =
            [ a + b; a * b; int64 (sprintf "%i%i" b a) ]

        File.load 7
        |> parse
        |> PSeq.filter (filter explode)
        |> PSeq.sumBy List.head
        |> should equal 105517128211543L
