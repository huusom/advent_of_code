module AdventOfCode.``2020``.``13``

#if INTERACTIVE
#load @"../Lib/references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 13 |> Seq.toArray

let solve_1 (input: string array) =
    let bus = int input[0]

    input[1]
    |> Text.splitOn ','
    |> Seq.choose (function
        | Int x -> Some x
        | _ -> None)
    |> List.ofSeq
    |> List.map (fun x -> x, x - bus % x)
    |> List.minBy snd
    |> fun (a, b) -> a * b

let departures input =
    input
    |> Text.splitOn ','
    |> Array.mapi (fun i ->
        function
        | "x" -> None
        | bus -> Some(int64 bus, int64 i))
    |> Seq.choose id
    |> List.ofSeq

let solve_2 (ts, step) (bus, i) =
    let ts' =
        Seq.initInfinite (int64 >> (*) step >> (+) ts)
        |> Seq.find (fun t -> (t + i) % bus = 0L)

    ts', (step * bus)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = source |> solve_1 |> should equal 3246

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source[1]
        |> departures
        |> List.fold solve_2 (0L, 1L)
        |> fst
        |> should equal 1010182346291467L
