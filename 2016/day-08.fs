module AdventOfCode.``2016``.``08``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 8

let show g =
    let h = Array2D.length1 g

    [ for y in 0 .. (h - 1) -> Text.toString g[y, *] ]
    |> String.concat System.Environment.NewLine

let step g l =
    let h = Array2D.length1 g
    let w = Array2D.length2 g

    match l with
    | Rx "rect (\d+)x(\d+)" [ a; b ] ->
        for y in 0 .. ((int b) - 1) do
            for x in 0 .. ((int a) - 1) do
                Array2D.set g y x '#'

    | Rx "rotate column x=(\d+) by (\d+)" [ a; b ] ->
        let x = int a
        let p = int b
        let t = g[*, x]

        for y in 0 .. (h - 1) do
            g[(y + p) % h, x] <- t[y]

    | Rx "rotate row y=(\d+) by (\d+)" [ a; b ] ->
        let y = int a
        let p = int b
        let t = g[y, *]

        for x in 0 .. (w - 1) do
            g[y, (x + p) % w] <- t[x]
    | _ -> huh l 

    g

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.fold step (Array2D.create 6 50 '.')
        |> show
        |> Seq.sumBy (function
            | '#' -> 1
            | _ -> 0)
        |> should equal 128

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.fold step (Array2D.create 6 50 '.')
        |> show
        |> should
            equal
            @"####..##...##..###...##..###..#..#.#...#.##...##..
#....#..#.#..#.#..#.#..#.#..#.#..#.#...##..#.#..#.
###..#..#.#..#.#..#.#....#..#.####..#.#.#..#.#..#.
#....#..#.####.###..#.##.###..#..#...#..####.#..#.
#....#..#.#..#.#.#..#..#.#....#..#...#..#..#.#..#.
####..##..#..#.#..#..###.#....#..#...#..#..#..##.."
