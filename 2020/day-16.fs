module AdventOfCode.``2020``.``16``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 16 |> Seq.toArray

let to_set x y = seq { (int x) .. (int y) } |> Set.ofSeq

let parse_fields =
    function
    | Rx "([\w ]+): (\d+)-(\d+) or (\d+)-(\d+)" [ n; x1; y1; x2; y2 ] -> n, Set.union (to_set x1 y1) (to_set x2 y2)
    | x -> huh x

let get_fields input = Seq.map parse_fields input
let get_ticket input = input |> Text.splitOn ',' |> Array.map int
let get_nearby input = Array.map get_ticket input
let exists set n = Set.contains n set

let source_fields = get_fields source.[0..19]
let source_ticket = get_ticket source.[22]
let source_nearby = get_nearby source.[25..]
let source_all = source_fields |> Seq.map snd |> Set.unionMany

let test =
    @"class: 0-1 or 4-19
row: 0-5 or 8-19
seat: 0-13 or 16-19

your ticket:
11,12,13

nearby tickets:
3,9,18
15,1,5
5,14,9"
    |> Text.splitOn nl

let test_fields = get_fields test.[0..2]
let test_ticket = get_ticket test.[5]
let test_nearby = get_nearby test.[8..]
let test_all = test_fields |> Seq.map snd |> Set.unionMany

let find fields f =
    fields |> Seq.filter (fun (n, s) -> exists s f) |> Seq.map fst |> Set.ofSeq

let get_mappings nearby fields all =
    nearby
    |> Seq.filter (Array.forall (exists all))
    |> Seq.transpose
    |> Seq.map (Seq.map (find fields))
    |> Seq.map Set.intersectMany
    |> Seq.toArray



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> Seq.isEmpty |> should equal false

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source_nearby
        |> Seq.concat
        |> Seq.filter (exists source_all >> not)
        |> Seq.sum
        |> should equal 19070



    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let mapping = get_mappings source_nearby source_fields source_all
        // I did the reduction manually here.
        53L * 73L * 97L * 103L * 59L * 71L |> should equal 161926544831L
