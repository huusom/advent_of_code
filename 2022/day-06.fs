module AdventOfCode.``2022``.``06``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.text 6

let find size input =
    input
    |> Seq.windowed size
    |> Seq.findIndex (Set.ofArray >> Set.count >> (=) size)
    |> (+) size

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = source |> find 4 |> should equal 1566

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = source |> find 14 |> should equal 2265
