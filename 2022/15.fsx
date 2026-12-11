#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let (|Int|_|) (s: string) =
    match System.Int32.TryParse(s) with
    | true, v -> Some v
    | _ -> None

let manhattan (ax, ay) (bx, by) = abs (ax - bx) + abs (ay - by)

type Sensor =
    { Position: int * int
      Beacon: int * int
      Distance: int }

let create a b =
    { Position = a
      Beacon = b
      Distance = manhattan a b }

let parse =
    function
    | Rx @"^Sensor at x=(-?\d+), y=(-?\d+): closest beacon is at x=(-?\d+), y=(-?\d+)" [ Int x1; Int y1; Int x2; Int y2 ] ->
        create (x1, y1) (x2, y2)
    | x -> References.unreachable x

let slice row (s: Sensor) =
    match s.Distance - abs (row - snd s.Position) with
    | dx when dx >= 0 -> Some(fst s.Position - dx, fst s.Position + dx)
    | _ -> None

let covered row sensors =
    sensors
    |> Seq.choose (slice row)
    |> List.ofSeq
    |> List.sortBy fst
    |> List.fold
        (fun acc (a, b) ->
            match acc with
            | [] -> [ (a, b) ]
            | (ca, cb) :: rest -> if a <= cb + 1 then (ca, max cb b) :: rest else (a, b) :: acc)
        []

let sensors = source |> Seq.map parse |> List.ofSeq

// sanity: example
let ex =
    """Sensor at x=2, y=18: closest beacon is at x=-2, y=15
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
Sensor at x=20, y=1: closest beacon is at x=15, y=3""".Split('\n')
    |> Array.map parse
    |> List.ofArray

let notBeaconRow row (s: Sensor) = snd s.Beacon <> row

let exRow = covered 10 ex

let exCoveredCount =
    let total = exRow |> List.sumBy (fun (a, b) -> b - a + 1)

    let beacons =
        ex
        |> List.filter (fun s -> snd s.Beacon = 10)
        |> List.map (fun s -> fst s.Beacon)
        |> List.distinct
        |> List.length

    total - beacons

if exCoveredCount <> 26 then
    failwithf "example p1 = %d" exCoveredCount

// 2022/15 [1]: 5838453
let row = 2000000

let merged = covered row sensors

let beaconsOnRow =
    sensors
    |> List.filter (fun s -> snd s.Beacon = row)
    |> List.map (fun s -> fst s.Position)
    |> List.distinct
    |> List.length

// note: a beacon position that differs from its sensor position could still
// lie on the row; count distinct beacon x positions covered
let beaconXs =
    sensors
    |> List.filter (fun s -> snd s.Beacon = row)
    |> List.map (fun s -> fst s.Beacon)
    |> List.distinct

let excluded =
    beaconXs
    |> List.sumBy (fun bx ->
        if merged |> List.exists (fun (a, b) -> bx >= a && bx <= b) then 1 else 0)

(merged |> List.sumBy (fun (a, b) -> b - a + 1)) - excluded
|> References.show date 1

// part 2: the only uncovered point within 0..4000000
// the point sits just outside some diamonds, i.e. at intersections of the
// perimeter lines x+y = c and x-y = c' of sensors
let inBox limit (x, y) = x >= 0 && x <= limit && y >= 0 && y <= limit

let perimLines (s: Sensor) =
    let r = s.Distance + 1
    let sx, sy = s.Position
    [ sx + sy + r; sx + sy - r ], [ sx - sy + r; sx - sy - r ]

let candidates limit (ss: Sensor list) =
    let asLines = ss |> List.collect (perimLines >> fst)
    let bsLines = ss |> List.collect (perimLines >> snd)

    [ for c1 in asLines do
        for c2 in bsLines do
            if (c1 + c2) % 2 = 0 then
                let x = (c1 + c2) / 2
                let y = (c1 - c2) / 2

                for dx in [ -1 .. 1 ] do
                    for dy in [ -1 .. 1 ] do
                        let p = (x + dx, y + dy)

                        if inBox limit p then
                            yield p ]
    |> List.distinct

let distress =
    candidates 4000000 sensors
    |> List.find (fun p -> sensors |> List.forall (fun s -> manhattan p s.Position > s.Distance))

// sanity: example gives 14,11 -> 4000000*x + y = 56000011
let exDistress =
    candidates 20 ex
    |> List.find (fun p -> ex |> List.forall (fun s -> manhattan p s.Position > s.Distance))

if exDistress <> (14, 11) then
    failwithf "example p2 = %A" exDistress

// 2022/15 [2]
(4000000L * int64 (fst distress) + int64 (snd distress)) |> References.show date 2
