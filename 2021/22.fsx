#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let (|Int|_|) (s: string) =
    match System.Int32.TryParse(s) with
    | true, v -> Some v
    | _ -> None

type Cuboid =
    { x1: int
      x2: int
      y1: int
      y2: int
      z1: int
      z2: int }

let init x1 x2 y1 y2 z1 z2 =
    { x1 = x1
      x2 = x2
      y1 = y1
      y2 = y2
      z1 = z1
      z2 = z2 }

let parse =
    function
    | Rx @"^on x=(-?\d+)..(-?\d+),y=(-?\d+)..(-?\d+),z=(-?\d+)..(-?\d+)" [ Int x1; Int x2; Int y1; Int y2; Int z1; Int z2 ] -> true, init x1 x2 y1 y2 z1 z2
    | Rx @"^off x=(-?\d+)..(-?\d+),y=(-?\d+)..(-?\d+),z=(-?\d+)..(-?\d+)" [ Int x1; Int x2; Int y1; Int y2; Int z1; Int z2 ] -> false, init x1 x2 y1 y2 z1 z2
    | x -> References.unreachable x

let inside v = v >= -50 && v <= 50

let inRange cuboid =
    inside cuboid.x1
    && inside cuboid.x2
    && inside cuboid.y1
    && inside cuboid.y2
    && inside cuboid.z1
    && inside cuboid.z2

let volume cuboid =
    let dx = int64 (cuboid.x2 - cuboid.x1 + 1)
    let dy = int64 (cuboid.y2 - cuboid.y1 + 1)
    let dz = int64 (cuboid.z2 - cuboid.z1 + 1)
    dx * dy * dz

let intersect this that =
    let x1 = max this.x1 that.x1
    let x2 = min this.x2 that.x2
    let y1 = max this.y1 that.y1
    let y2 = min this.y2 that.y2
    let z1 = max this.z1 that.z1
    let z2 = min this.z2 that.z2

    if x1 <= x2 && y1 <= y2 && z1 <= z2 then
        Some(init x1 x2 y1 y2 z1 z2)
    else
        None

// inclusion-exclusion: adding a step flips signs of overlaps with existing pieces
let folder existing (action, cuboid) =
    let overlaps =
        existing
        |> List.choose (fun (a, e) -> intersect e cuboid |> Option.map (fun i -> (not a), i))

    if action then
        (action, cuboid) :: overlaps @ existing
    else
        overlaps @ existing

let total parsed =
    parsed
    |> Seq.fold folder []
    |> Seq.sumBy (function
        | true, cuboid -> volume cuboid
        | false, cuboid -> -(volume cuboid))

// sanity: small example (rules limited to -50..50)
let ex =
    """on x=10..12,y=10..12,z=10..12
on x=11..13,y=11..13,z=11..13
off x=9..11,y=9..11,z=9..11
on x=10..10,y=10..10,z=10..10""".Split('\n')

if total (Seq.map parse ex) <> 39L then
    failwithf "small example = %d" (total (Seq.map parse ex))

// 2021/22 [1]: 533863
let parsed = source |> Seq.map parse

parsed
|> Seq.filter (snd >> inRange)
|> total
|> References.show date 1

// 2021/22 [2]: 1261885414840992
parsed |> total |> References.show date 2
