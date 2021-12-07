module AdventOfCode.``2016``.``21``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 21

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = ()

