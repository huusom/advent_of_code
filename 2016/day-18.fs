module AdventOfCode.``2016``.``18``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.text 18

let is_trap =
    function
    | "^^."
    | ".^^"
    | "^.."
    | "..^" -> '^'
    | _ -> '.'

let next row =
    sprintf ".%s." row
    |> Seq.windowed 3
    |> Seq.map (System.String >> is_trap)
    |> System.String.Concat

let counter =
    Seq.sumBy (function
        | '.' -> 1
        | _ -> 0)

let rec count row total =
    function
    | 0 -> total
    | i -> count (next row) (total + counter row) (i - 1)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = count source 0 40 |> should equal 2016

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        count source 0 400000 |> should equal 19998750
