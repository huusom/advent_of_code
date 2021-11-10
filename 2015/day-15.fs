module AdventOfCode.``2015``.``15``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open FSharp.Collections.ParallelSeq

let source = File.load 15

let parse =
    function
    | Rx "\w+: capacity (-?\d+), durability (-?\d+), flavor (-?\d+), texture (-?\d+), calories (-?\d+)"
         [ c; d; f; t; cal ] ->

        [| (int c)
           (int d)
           (int f)
           (int t)
           (int cal) |]
    | t -> failwithf "Huh: '%s'" t

let recipies = source |> Seq.map parse |> Seq.cache

let comps =
    seq {
        for a in 1 .. 97 do
            for b in 1 .. 97 do
                for c in 1 .. 97 do
                    for d in 1 .. 97 do
                        if (a + b + c + d) = 100 then
                            yield [| a; b; c; d |]
    }

let mix r t =
    [ 0 .. 3 ]
    |> Seq.map (fun i -> (Array.item i r) * t)

let cookie ingredients teaspoons =
    let properies =
        teaspoons
        |> Seq.map2 mix ingredients
        |> Seq.reduce (Seq.map2 (+))

    if Seq.exists (fun i -> i <= 0) properies then
        0
    else
        properies |> Seq.reduce (*)

let calories ingredients teaspoons =
    ingredients
    |> Seq.map (Array.last)
    |> Seq.map2 (*) teaspoons
    |> Seq.sum
    |> (=) 500

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        comps
        |> PSeq.map (cookie recipies)
        |> PSeq.max
        |> should equal 222870

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        comps
        |> PSeq.filter (calories recipies)
        |> PSeq.map (cookie recipies)
        |> PSeq.max
        |> should equal 117936
