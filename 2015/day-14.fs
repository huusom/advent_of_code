module AdventOfCode.``2015``.``14``
#if INTERACTIVE

System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"..\Tools\references.fsx"
#endif


open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 14

let dist time (n, s, t, r) =
    match Math.div time (t + r) with
    | (c, 0) -> n, c * s * t
    | (c, r) -> n, c * s * t + (min r t) * s

let parse =
    function
    | Rx "(\w+) can fly (\d+) km/s for (\d+) seconds, but then must rest for (\d+) seconds."
      [ n; s; t; r ] -> n, (int s), (int t), (int r)
    | x -> failwithf "Huh: '%s'" x

let score points name =
    match Map.tryFind name points with
    | None -> Map.add name 1 points
    | Some p -> Map.add name (p + 1) points

let first reindeers time =
    reindeers
    |> Seq.map (dist time)
    |> Seq.groupBy snd
    |> Seq.maxBy fst
    |> snd
    |> Seq.map fst

type Test(output : Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``have source file``() = source |> should not' (be None)

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 1 is correct``() =
        source
        |> Seq.map parse
        |> Seq.map (dist 2503)
        |> Seq.maxBy snd
        |> snd
        |> should equal 2655

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct``() =
        let reindeers = source |> Seq.map parse
        seq { 1..2503 }
        |> Seq.collect (first reindeers)
        |> Seq.fold (score) Map.empty
        |> Map.toSeq
        |> Seq.maxBy snd
        |> snd
        |> should equal 1059
