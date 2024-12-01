module AdventOfCode.``2016``.``03``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 3

let tokenize input =
    input
    |> Text.splitOnRemoveEmpty ' '
    |> Seq.map (int)

let possible (input: int seq) =
    let i = input |> Seq.sortDescending
    let h = i |> Seq.head
    let t = i |> Seq.tail |> Seq.sum

    if t > h then Some input else None


let possible' (a: int [,]) =
    seq {
        a[*, 0]
        a[*, 1]
        a[*, 2]
    }
    |> Seq.map Seq.sortDescending
    |> Seq.choose possible

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.map tokenize
        |> Seq.choose possible
        |> Seq.length
        |> should equal 1050


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.map tokenize
        |> Seq.chunkBySize 3
        |> Seq.map array2D
        |> Seq.collect possible'
        |> Seq.length
        |> should equal 1921
