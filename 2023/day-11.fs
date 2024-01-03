module AdventOfCode.``2023``.``11``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"..\Lib\references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let source = File.load 11

let test =
    @"...#......
.......#..
#.........
..........
......#...
.#........
.........#
..........
.......#..
#...#....."
    |> Text.splitOn nl

let grid = Grid.ofStrings source

let w, h = Grid.size grid

let stars =
    seq {
        for x in 0 .. w - 1 do
            for y in 0 .. h - 1 do
                if (Grid.get grid (x, y)) = '#' then
                    yield (int64 x, int64 y)
    }


let rows =
    seq {
        for y in 0 .. h - 1 do
            if grid[y, *] |> Seq.contains '#' |> not then
                yield y
    }
    |> Seq.map int64
    |> List.ofSeq

let columns =
    seq {
        for x in 0 .. w - 1 do
            if grid[*, x] |> Seq.contains '#' |> not then
                yield x
    }
    |> Seq.map int64
    |> List.ofSeq

let shift i (x: int64, y: int64) =
    let x' =
        columns |> List.filter ((>) x) |> List.length |> int64 |> (*) (i - 1L) |> (+) x

    let y' =
        rows |> List.filter ((>) y) |> List.length |> int64 |> (*) (i - 1L) |> (+) y

    x', y'


let manhattan a (b : int64 * int64) =
    abs (fst a - fst b) + abs (snd a - snd b)

let stars' = stars |> Seq.map (shift 1000000L) |> Seq.toList

stars'
|> Math.combinationOfMax 2
|> List.map (fun [ a; b ] -> manhattan a b)
|> List.sum







type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact>]
    let ``puzzle 2 is correct`` () = ()
