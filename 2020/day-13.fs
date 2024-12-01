module AdventOfCode.``2020``.``13``

#if INTERACTIVE
#load @"../Lib/references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

open FsUnit.Xunit
open Xunit


let source = AdventOfCode.Lib.File.load 13

let puzzle_1 () = 0

let puzzle_2 () = 0

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = puzzle_1 () |> should not' (equal 0)

    [<Fact>]
    let ``puzzle 2 is correct`` () = puzzle_2 () |> should not' (equal 0)

