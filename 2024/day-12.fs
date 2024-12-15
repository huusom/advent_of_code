module AdventOfCode.``2024``.``12``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let source = File.load 12

let test =
    @"RRRRIICCFF
RRRRIICCCF
VVRRRCCFFF
VVRCCCJFFF
VVVVCJJCFE
VVIVCCJJEE
VVIIICJJEE
MIIIIIJJEE
MIIISIJEEE
MMMISSJEEE"
    |> Text.splitOn nl

let regionFrom grid location =
    let q = System.Collections.Generic.Queue<int * int>()
    let s = System.Collections.Generic.HashSet<int * int>()

    q.Enqueue(location)
    let plant = Grid.get grid location

    while q.Count > 0 do
        let loc = q.Dequeue()

        if s.Contains loc |> not then
            ignore (s.Add loc)

            Grid.neighbors grid loc
            |> List.filter (Grid.get grid >> (=) plant)
            |> List.filter (s.Contains >> not)
            |> List.iter (q.Enqueue)

    plant, s

let regionsOf grid =
    seq {
        let s = grid |> Grid.coords |> System.Collections.Generic.HashSet

        while s.Count > 0 do
            let region = regionFrom grid (s |> Seq.head)
            s.ExceptWith(region |> snd)
            yield region
    }

let perimeterOf grid (plant, plots) =
    let sidesOf loc =
        let n = Grid.neighbors grid loc |> List.map (Grid.get grid)
        n |> List.filter ((<>) plant) |> List.length |> (+) (4 - n.Length)

    plots |> Seq.sumBy sidesOf



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let priceOf grid region =
            let a = region |> snd |> Seq.length
            let p = perimeterOf grid region
            a * p

        let grid = File.load 12 |> Grid.ofStrings
        grid |> regionsOf |> Seq.sumBy (priceOf grid) |> should equal 1352976

    [<Fact>]
    let ``puzzle 2 is correct`` () = Assert.Fail "Not solved yet!"
