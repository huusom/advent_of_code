module AdventOfCode.``2018``.``19``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 19

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact(Skip = "Not Yet!")>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () = ()

