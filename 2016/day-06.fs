module AdventOfCode.``2016``.``06``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 6

let correct f input =
    input 
    |> Seq.transpose
    |> Seq.map (Seq.countBy id >> f snd >> fst)
    |> Text.toString

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = source |> correct (Seq.maxBy) |> should equal "xhnqpqql"

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =  source |> correct (Seq.minBy) |> should equal "brhailro"
