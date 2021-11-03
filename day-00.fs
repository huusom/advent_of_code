module AdventOfCode.``{year}``.``{day}``

#if INTERACTIVE
#load @"..\Lib\references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load {day}

let puzzle_1 () = 0

let puzzle_2 () = 0

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact(Skip = "Not Yet!")>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 1 is correct`` () = puzzle_1 () |> should not' (equal 0)

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () = puzzle_2 () |> should not' (equal 0)
