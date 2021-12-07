module AdventOfCode.``2021``.``07``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.text 7 |> split ',' |> Seq.map int

let mi = Seq.min source
let ma = Seq.max source

let fuel source pos =
    Seq.sumBy (fun crab -> abs (crab - pos)) source

let memoize =
    [ mi .. ma ]
    |> List.mapFold (fun p c -> (c + p), (c + p)) 0
    |> fst
    |> Array.ofList

let fuel' source pos =
    Seq.sumBy (fun crab -> memoize.[abs (crab - pos)]) source


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        [ mi .. ma ]
        |> Seq.minBy (fuel source)
        |> (fuel source)
        |> should equal 344735

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        [ mi .. ma ]
        |> Seq.minBy (fuel' source)
        |> (fuel' source)
        |> should equal 96798233
