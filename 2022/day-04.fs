module AdventOfCode.``2022``.``04``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 4

let test =
    @"2-4,6-8
2-3,4-5
5-7,7-9
2-8,3-7
6-6,4-6
2-6,4-8"
    |> Text.splitOn nl

let parse input =
    let tokenize =
        function
        | Rx @"(\d+)-(\d+),(\d+)-(\d+)" [ a; b; c; d ] -> (int a, int b), (int c, int d)
        | x -> huh x

    let setify ((a, b), (c, d)) =
        (Set.ofList [ a..b ]), (Set.ofList [ c..d ])

    input |> Seq.map tokenize |> Seq.map setify

let solve_1 (s1, s2) =
    (Set.isSubset s1 s2) || (Set.isSubset s2 s1)

let solve_2 (s1, s2) =
    Set.intersect s1 s2 |> Seq.isEmpty |> not

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> parse
        |> Seq.filter solve_1
        |> Seq.length
        |> should equal 466


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> parse
        |> Seq.filter solve_2
        |> Seq.length
        |> should equal 865
