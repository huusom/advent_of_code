module AdventOfCode.``2021``.``06``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.text 6 |> Text.splitOn ',' |> Seq.map int

let next (arr : int64 array) _ = 
    [| 
        arr.[1]
        arr.[2]
        arr.[3]
        arr.[4]
        arr.[5]
        arr.[6]
        arr.[7] + arr.[0]
        arr.[8]
        arr.[0]
    |]

let one_fish days timer =
    let timers = Array.zeroCreate 9
    timers.[timer] <- 1L

    seq { 1..days } |> Seq.fold next timers |> Array.sum

let all_fishies days timers =
    let memoize =
        Array.init (1 + Seq.max timers) (one_fish days)

    timers |> Seq.map (Array.get memoize) |> Seq.sum

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    let fishes = "3,4,3,1,2" |> Text.splitOn ',' |> Seq.map int

    [<Theory>]
    [<InlineData(18, 26L)>]
    [<InlineData(80, 5934L)>]
    [<InlineData(256, 26984457539L)>]
    let test_1 (days, count) =
        fishes |> all_fishies days |> should equal count


    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source |> all_fishies 80 |> should equal 351092L

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source
        |> all_fishies 256
        |> should equal 1595330616005L
