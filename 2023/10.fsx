#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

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
    |> fun a -> abs a / 2

let getSafe (grid: char Grid.Grid) (x, y) =
    if Grid.inBounds grid (x, y) then
        Grid.get grid (x, y)
    else
        '.'

let findStart grid =
    let s = Grid.find grid 'S'

    let d =
        [ N; S; E; W ]
        |> List.find (fun d ->
            let c = move s d

            match Map.tryFind (getSafe grid c) directions with
            | Some ds -> List.contains (inv d) ds
            | None -> false) // pick a loop-adjacent direction

    (s, d)

let loopOf grid start =
    [ yield fst start
      yield! Seq.unfold (unfold grid) start |> List.ofSeq ]

// sanity: example (square loop, farthest = 4)
let exSq =
    Grid.ofStrings [ "....."; ".S-7."; ".|.|."; ".L-J."; "....." ]

let exSqLen = Seq.unfold (unfold exSq) (findStart exSq) |> Seq.length

if exSqLen / 2 + exSqLen % 2 <> 4 then
    failwithf "example p1(square) = %d" exSqLen

// sanity: example (big loop, farthest = 8)
let ex =
    Grid.ofStrings [ "..F7."; ".FJ|."; "SJ.L7"; "|F--J"; "LJ..." ]

let exLen = Seq.unfold (unfold ex) (findStart ex) |> Seq.length

if exLen / 2 + exLen % 2 <> 8 then
    failwithf "example p1 = %d" exLen

// sanity: example part 2 (enclosed = 4)
let ex2 =
    Grid.ofStrings
        [ "..........."
          ".S-------7."
          ".|F-----7|."
          ".||.....||."
          ".||.....||."
          ".|L-7.F-J|."
          ".|..|.|..|."
          ".L--J.L--J."
          "..........." ]

let ex2Start = findStart ex2
let ex2Path = loopOf ex2 ex2Start

let ex2Area =
    shoelace (seq { yield! ex2Path; yield fst ex2Start })

let ex2L = List.length ex2Path

if ex2Area - ex2L / 2 + 1 <> 4 then
    failwithf "example p2: area=%d len=%d -> %d" ex2Area ex2L (ex2Area - ex2L / 2 + 1)

let grid = Grid.ofStrings source
let start = findStart grid
let length = Seq.unfold (unfold grid) start |> Seq.length

// 2023/10 [1]: 6714
length / 2 + length % 2 |> References.show date 1

let path = loopOf grid start
let a = shoelace (seq { yield! path; yield fst start })
let l = List.length path

// 2023/10 [2]: 429
a - l / 2 + 1 |> References.show date 2
