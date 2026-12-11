#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.toArray

// pixels = cells whose value differs from the infinite background
let prep (input: string array) =
    let algorithm = input.[0] |> Seq.map (function | '#' -> 1 | _ -> 0) |> Seq.toArray

    let pixels =
        seq {
            for y in 0 .. input.Length - 3 do
                for x in 0 .. input[y + 2].Length - 1 do
                    if input.[y + 2][x] = '#' then yield (x, y)
        }
        |> Set.ofSeq

    algorithm, pixels, 0, 0

let neighbors (x, y) =
    [ for dy in -1 .. 1 do
        for dx in -1 .. 1 do
            (x + dx, y + dy) ]

let enhance (algorithm: int array, pixels: Set<int * int>, gen: int, infinite: int) =
    let bounds =
        [ for (x, y) in pixels do
            for p in neighbors (x, y) do
                p ]
        |> Set.ofList

    let next =
        bounds
        |> Set.filter (fun c ->
            let rec bits i =
                function
                | [] -> 0
                | n :: ns ->
                    // value = infinite XOR (n differs from background)
                    let v = if Set.contains n pixels then 1 - infinite else infinite
                    v * pown 2 i + bits (i - 1) ns

            let idx =
                neighbors c |> List.sortBy (fun (x, y) -> y, x) |> bits 8

            let nextInfinite = algorithm.[if infinite = 1 then 511 else 0]

            // cell belongs to new pixel set if its value differs from new bg
            algorithm.[idx] <> nextInfinite)

    let nextInfinite = algorithm.[if infinite = 1 then 511 else 0]
    algorithm, next, gen + 1, nextInfinite

// sanity: example
let ex =
    """..#.#..#####.#.#.#.###.##.....###.##.#..###.####..#####..#....#..#..##..###..######.###...####..#..#####..##..#.#####...##.#.#..#.##..#.#......#.###.######.###.####...#.##.##..#..#..#####.....#.#....###..#.##......#.....#..#..#..##..#...##.######.####.####.#.#...#.......#..#.#.#...####.##.#......#..#...##.#.##..#...##.#.##..###.#......#.#.......#.#.#.####.###.##...#.....####.#..#..#.##.#....##..#.####....##...##..#...#......#.#.......#.......##..####..#...#.#.#...##..#.#..###..#####........#..####......#..#

#..#.
#....
##..#
..#..
..###""".Split('\n')
    |> Array.map (fun (s: string) -> s.TrimEnd '\r')

let litCount (_, pixels, _, infinite) =
    if infinite = 0 then Set.count pixels
    else failwith "infinite lit pixels"

let exAfter2 = ex |> prep |> enhance |> enhance |> litCount
if exAfter2 <> 35 then failwithf "example after 2 = %i" exAfter2

let exAfter50 =
    Seq.init 50 id |> Seq.fold (fun s _ -> enhance s) (ex |> prep) |> litCount

if exAfter50 <> 3351 then failwithf "example after 50 = %i" exAfter50

let solve n input =
    Seq.init n id
    |> Seq.fold (fun s _ -> enhance s) (prep input)
    |> litCount

// 2021/20 [1]
solve 2 source |> References.show date 1

// 2021/20 [2]
solve 50 source |> References.show date 2
