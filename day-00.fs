module AdventOfCode.``{year}``.``{day}``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load {day}

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact(Skip = "Not Yet!")>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () = ()
