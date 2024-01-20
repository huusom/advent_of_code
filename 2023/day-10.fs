module AdventOfCode.``2023``.``10``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let source = File.load 10

let test =
    @"..F7.
.FJ|.
SJ.L7
|F--J
LJ..."
    |> Text.splitOn nl


type Compass =
    | N
    | S
    | E
    | W

let inv =
    function
    | N -> S
    | S -> N
    | E -> W
    | W -> E


let move (x, y) =
    function
    | N -> (x, y - 1)
    | S -> (x, y + 1)
    | E -> (x + 1, y)
    | W -> (x - 1, y)


let directions =
    [ '7', [ S; W ]
      '-', [ W; E ]
      'L', [ N; E ]
      '|', [ N; S ]
      'F', [ S; E ]
      'J', [ N; W ] ]
    |> Map.ofList


let unfold grid (a, b) =
    let c = move a b
    let d = Grid.get grid c
    let e = Map.tryFind d directions
    let f = Option.map (List.find ((<>) (inv b))) e
    Option.map (fun d -> c, (c, d)) f


let shoelace path =
    path
    |> Seq.pairwise
    |> Seq.sumBy (fun ((x, y), (x', y')) -> (y + y') * (x - x'))
    |> fun a -> (abs a) / 2


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let grid = Grid.ofStrings source
        let lenght = ((104, 18), N) |> Seq.unfold (unfold grid) |> Seq.length

        lenght / 2 + lenght % 2 |> should equal 6714



    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let start = ((104, 18), N)
        let grid = source |> Grid.ofStrings
        
        
        let path =
            seq {
                yield fst start
                yield! start |> Seq.unfold (unfold grid) |> List.ofSeq

            }

        let a = shoelace path
        let l = Seq.length path

        a - l / 2 + 1 |> should equal 429
