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
    [<Fact>]
    let ``puzzle 1 is correct`` () = source |> find 4 |> should equal 1566

    [<Fact>]
    let ``puzzle 2 is correct`` () = source |> find 14 |> should equal 2265
