module AdventOfCode.``2021``.``17``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools
open FSharp.Collections.ParallelSeq

let source = File.load 17

let target = [| 117; 164; -140; -89 |]

let in_target (x, y) =
    x >= target.[0] && x <= target.[1] && y <= target.[3] && y >= target.[2]

let step ((x, y), (dx, dy)) =
    let x' = x + dx
    let y' = y + dy

    if x' > target.[1] || y' < target.[2] then
        None
    else
        let dx' = max 0 (dx - 1)
        let dy' = dy - 1
        Some((x', y'), ((x', y'), (dx', dy')))


let calc d =
    let steps = Seq.unfold step ((0, 0), d)

    if Seq.exists in_target steps then
        let m = steps |> Seq.maxBy snd |> snd
        Some m
    else
        None


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        seq {
            for dx in 2 .. 164 do
                for dy in -500 .. 500 do
                    dx, dy
        }
        |> PSeq.choose calc
        |> PSeq.max
        |> should equal 9730


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        seq {
            for dx in 2 .. 164 do
                for dy in -500 .. 500 do
                    dx, dy
        }
        |> PSeq.choose calc
        |> PSeq.length
        |> should equal 4110
