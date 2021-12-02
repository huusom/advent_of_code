module AdventOfCode.``2021``.``01``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.loadWith (int) 1 

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.pairwise
        |> Seq.filter (fun (a, b) -> b > a)
        |> Seq.length
        |> should equal 1711

    [<Fact>]
    let ``puzzle 2 is correct`` () = 
        source
        |> Seq.windowed 3
        |> Seq.map (Seq.sum)
        |> Seq.pairwise 
        |> Seq.filter (fun (a, b) -> b > a)
        |> Seq.length
        |> should equal 1743
