module AdventOfCode.``2024``.``08``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections


let source = File.load 08

let test =
    @"............
........0...
.....0......
.......0....
....0.......
......A.....
............
............
........A...
.........A..
............
............"
    |> Text.splitOn nl


let parse size i =
    function
    | '.' -> None
    | c -> Some(c, (i / size, i % size))

let nodesOf input =
    let size = input |> Seq.length

    input
    |> String.concat ""
    |> Seq.mapi (parse size)
    |> Seq.choose id
    |> Seq.groupBy fst
    |> Seq.map snd
    |> Seq.map (Seq.map snd)
    |> fun r -> size, r


let antinode (a, b) =
    let dx = fst b - fst a
    let dy = snd b - snd a
    (fst b + dx), (snd b + dy)

let boundOf size (x, y) =
    x >= 0 && y >= 0 && x < size && y < size

let mapPairs mapper nodes =
    nodes
    |> Seq.allPairs nodes
    |> Seq.filter (fun (a, b) -> a <> b)
    |> Seq.map mapper

let size, nodes = nodesOf test

let antinodeSeq size ((x0, y0), (x1, y1)) = 
    let dx = x1 - x0
    let dy = y1 - y0

    let d =
        if (abs dx) > (abs dy) then
            (size - x1) / (abs dx)
        else
            (size - y1) / (abs dy)

    [ for i in 1.. d do (x1 + i * dx), (y1 + i * dy)]

nodes 
|> Seq.collect (mapPairs (antinodeSeq size))
|> Seq.concat
|> Seq.filter (boundOf size) 
|> Seq.distinct
|> Seq.length

let a = 2,5
let b = 4, 4

antinodeSeq size (a,b)
antinodeSeq size (b, a)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let size, nodes = File.load 08 |> nodesOf

        nodes
        |> Seq.collect (mapPairs antinode)
        |> Seq.filter (boundOf size)
        |> Seq.distinct
        |> Seq.length
        |> should equal 273


    [<Fact>]
    let ``puzzle 2 is correct`` () = Assert.Fail "Not solved yet!"
