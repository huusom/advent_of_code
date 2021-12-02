module AdventOfCode.``2015``.``24``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.loadWith int64 24 |> Seq.toList

let entanglement groups inputs =
    let weight = (Seq.sum inputs) / (int64 groups)
    let max = (Seq.length inputs) / groups - 1

    seq { 2 .. max }
    |> Seq.map (fun n -> Math.combinationOfMax n inputs)
    |> Seq.concat
    |> Seq.filter (List.sum >> (=) weight) //(fun l -> weight = (List.sum l))
    |> Seq.groupBy (List.length)
    |> Seq.minBy fst
    |> snd
    |> Seq.map (Seq.reduce (*))
    |> Seq.min

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> entanglement 3
        |> should equal 10723906903L

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source |> entanglement 4 |> should equal 74850409L
