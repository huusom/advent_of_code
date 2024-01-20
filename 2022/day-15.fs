module AdventOfCode.``2022``.``15``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Math

let source = File.load 15

let test =
    @"Sensor at x=2, y=18: closest beacon is at x=-2, y=15
Sensor at x=9, y=16: closest beacon is at x=10, y=16
Sensor at x=13, y=2: closest beacon is at x=15, y=3
Sensor at x=12, y=14: closest beacon is at x=10, y=16
Sensor at x=10, y=20: closest beacon is at x=10, y=16
Sensor at x=14, y=17: closest beacon is at x=10, y=16
Sensor at x=8, y=7: closest beacon is at x=2, y=10
Sensor at x=2, y=0: closest beacon is at x=2, y=10
Sensor at x=0, y=11: closest beacon is at x=2, y=10
Sensor at x=20, y=14: closest beacon is at x=25, y=17
Sensor at x=17, y=20: closest beacon is at x=21, y=22
Sensor at x=16, y=7: closest beacon is at x=15, y=3
Sensor at x=14, y=3: closest beacon is at x=15, y=3
Sensor at x=20, y=1: closest beacon is at x=15, y=3"
    |> Text.splitOn nl


let x = fst
let y = snd

let manhattan a b = abs (x a - x b) + abs (y a - y b)

type Sensor =
    { Position: int * int
      Beacon: int * int
      Distance: int }

let create a b =
    { Position = a
      Beacon = b
      Distance = manhattan a b }

let slice row sensor =
    match sensor.Distance - abs (row - y sensor.Position) with
    | dx when dx >= 0 -> Some(x sensor.Position - dx, x sensor.Position + dx)
    | _ -> None

let range (a,b) = [a..b]

let parse =
    function
    | Rx @"^Sensor at x=(-?\d+), y=(-?\d+): closest beacon is at x=(-?\d+), y=(-?\d+)" [ x1; y1; x2; y2 ] ->
        create ((int x1), (int y1)) ((int x2), (int y2))
    | x -> huh x

let sensors = test |> Array.map parse |> List.ofArray

let combs =
    combinationOfMax 2 sensors
    |> List.choose (function
        | [ a; b ] -> Some(a, b)
        | _ -> None)
    |> List.filter (fun (a, b) ->
        (manhattan a.Position b.Position)
        - (a.Distance + b.Distance) = 1)




type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let sensors = source |> Seq.map parse
        let row = 2000000

        let existing =
            sensors
            |> Seq.choose (slice row)
            |> Seq.collect range
            |> Set.ofSeq

        seq {
            for s in sensors do
                if (y s.Beacon) = row then
                    yield x s.Beacon
        }
        |> Set.ofSeq
        |> Set.difference existing
        |> Set.count
        |> should equal 5838453


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = ()
