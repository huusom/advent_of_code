#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let grid = array2D (List.ofSeq source) // [y, x]

let h = Array2D.length1 grid
let w = Array2D.length2 grid

let stars =
    seq {
        for y in 0 .. h - 1 do
            for x in 0 .. w - 1 do
                if grid.[y, x] = '#' then
                    yield (int64 x, int64 y)
    }
    |> List.ofSeq

let rows =
    seq {
        for y in 0 .. h - 1 do
            if not (Seq.exists (fun x -> grid.[y, x] = '#') { 0 .. w - 1 }) then
                yield int64 y
    }
    |> List.ofSeq

let columns =
    seq {
        for x in 0 .. w - 1 do
            if not (Seq.exists (fun y -> grid.[y, x] = '#') { 0 .. h - 1 }) then
                yield int64 x
    }
    |> List.ofSeq

let shift i (x: int64, y: int64) =
    let x' = columns |> List.filter ((>) x) |> List.length |> int64 |> (*) (i - 1L)
    let y' = rows |> List.filter ((>) y) |> List.length |> int64 |> (*) (i - 1L)
    x + x', y + y'

let manhattan a b = abs (fst a - fst b) + abs (snd a - snd b)

let solve i =
    let s = stars |> List.map (shift i)

    s
    |> List.mapi (fun idx a -> s |> List.skip (idx + 1) |> List.map (manhattan a) |> List.sum)
    |> List.sum

// sanity: example
let ex =
    [ "...#......"
      ".......#.."
      "#........."
      ".........."
      "......#..."
      ".#........"
      ".........#"
      ".........."
      ".......#.."
      "#...#....." ]

let eval (input: string list) i =
    let g = array2D input

    let gh = Array2D.length1 g
    let gw = Array2D.length2 g

    let st =
        [ for y in 0 .. gh - 1 do
            for x in 0 .. gw - 1 do
                if g.[y, x] = '#' then yield (int64 x, int64 y) ]

    let rw =
        [ for y in 0 .. gh - 1 do
            if not (Seq.exists (fun x -> g.[y, x] = '#') { 0 .. gw - 1 }) then
                yield int64 y ]

    let cl =
        [ for x in 0 .. gw - 1 do
            if not (Seq.exists (fun y -> g.[y, x] = '#') { 0 .. gh - 1 }) then
                yield int64 x ]

    let sh (x: int64, y: int64) =
        let x' = cl |> List.filter ((>) x) |> List.length |> int64 |> (*) (i - 1L)
        let y' = rw |> List.filter ((>) y) |> List.length |> int64 |> (*) (i - 1L)
        x + x', y + y'

    let s = st |> List.map sh

    s
    |> List.mapi (fun idx a -> s |> List.skip (idx + 1) |> List.map (manhattan a) |> List.sum)
    |> List.sum

if eval ex 2L <> 374L then
    failwithf "example p1 = %d" (eval ex 2L)

if eval ex 10L <> 1030L then
    failwith "example p2 wrong"

// 2023/11 [1]
solve 2L |> References.show date 1

// 2023/11 [2]
solve 1000000L |> References.show date 2
