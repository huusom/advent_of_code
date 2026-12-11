#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let toIntGrid (input: string seq) =
    input |> Seq.map (fun (r: string) -> r |> Seq.map (fun c -> int c - 48) |> Array.ofSeq) |> Array.ofSeq

let nh = ref 0
let nw = ref 0

let neighbors (g: int[][]) (x, y) =
    [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]
    |> List.filter (fun (x, y) -> x >= 0 && y >= 0 && x < !nw && y < !nh)

// part 1: for each 0, number of distinct 9s reachable; part 2: number of distinct paths
let run (g: int[][]) =
    nh := Array.length g
    nw := g[0].Length

    let starts =
        [ for y in 0 .. !nh - 1 do
            for x in 0 .. !nw - 1 do
                if g[y][x] = 0 then yield (x, y) ]

    let rec walk pos n =
        seq {
            if n = 9 then
                yield pos
            else
                for nb in neighbors g pos do
                    if g[snd nb][fst nb] = n + 1 then
                        yield! walk nb (n + 1)
        }

    let scores = starts |> List.map (fun s -> walk s 0 |> Seq.distinct |> Seq.length) |> List.sum

    let ratings = starts |> List.map (fun s -> walk s 0 |> Seq.length) |> List.sum

    scores, ratings

// sanity: example
let ex =
    [ "89010123"
      "78121874"
      "87430939"
      "032510989"
      "986419876"
      "178908764"
      "111705355"
      "11110" ]

let exScores, exRatings = ex |> toIntGrid |> run

if exScores <> 36 then
    failwithf "example p1 = %d" exScores

if exRatings <> 81 then
    failwithf "example p2 = %d" exRatings

// 2024/10 [1]: 557
let scores, ratings = source |> toIntGrid |> run
scores |> References.show date 1

// 2024/10 [2]: 1062
ratings |> References.show date 2
