module AdventOfCode.``2022``.``08``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 8

let test =
    @"30373
25512
65332
33549
35390"
    |> split nl

let parse input =
    input
    |> array2D
    |> Array2D.map (fun (c: char) -> (int c) - 48)

let forest = test |> parse

let visible (forest: int array2d) (r, c) =
    let t = forest[r, c]
    let f = Array.exists (fun i -> i >= t)

    seq {
        yield forest[r, .. (c - 1)]
        yield forest[r, (c + 1) ..]
        yield forest[.. (r - 1), c]
        yield forest[(r + 1) .., c]
    }
    |> Seq.map f
    |> Seq.reduce (&&)
    |> (function
    | true -> 0
    | _ -> 1)


let scenic (forest: int array2d) (r, c) =
    let t = forest[r, c]
    let f s =
        match Seq.tryFindIndex (fun t' -> t' >= t) s with
        | None -> Seq.length s
        | Some i -> i + 1

    seq {
        yield forest[r, .. (c - 1)] |> Array.rev
        yield forest[.. (r - 1), c] |> Array.rev
        yield forest[(r + 1) .., c]
        yield forest[r, (c + 1) ..]
    }
    |> Seq.map (f)
    |> Seq.reduce (*)

let eval f g forest =
    let h = Array2D.length1 forest - 1
    let w = Array2D.length2 forest - 1

    seq {
        for r in 0..h do
            for c in 0..w -> f forest (r, c)
    }
    |> g



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> parse
        |> eval visible Seq.sum
        |> should equal 1538


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> parse
        |> eval scenic Seq.max
        |> should equal 496125
