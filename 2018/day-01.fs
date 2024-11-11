module AdventOfCode.``2018``.``01``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 01

let data = source |> Seq.map (int) |> Array.ofSeq

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        data
        |> Array.sum 
        |> should equal 553


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        let mutable i = 0
        let mutable freq = 0
        let mutable history = System.Collections.Generic.HashSet<int>()

        while history.Add freq do 
            freq <- freq + data[i % data.Length]
            i <- i + 1

        freq |> should equal 78724

