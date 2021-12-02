module AdventOfCode.``2015``.``17``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools
open FSharp.Collections.ParallelSeq

let source = File.load 17

let folder (a, b) l =
    match List.length l with
    | l' when l' < a -> l', 1
    | l' when l' = a -> a, (b + 1)
    | _ -> a, b

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.map int
        |> Seq.toList
        |> Math.combinations
        |> PSeq.filter (List.sum >> (=) 150)
        |> PSeq.length
        |> should equal 1638

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.map int
        |> Seq.toList
        |> Math.combinations
        |> PSeq.filter (List.sum >> (=) 150)
        |> PSeq.fold folder (150, 0)
        |> snd
        |> should equal 17
