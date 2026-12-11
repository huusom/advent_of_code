#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let dots =
    Seq.take 897 source
    |> Seq.map (function
        | Rx @"(\d+),(\d+)" [ x; y ] -> int x, int y
        | x -> References.unreachable x)
    |> Seq.toList

let left v (x, y) = if x < v then (x, y) else (2 * v - x, y)
let right h (x, y) = if y < h then (x, y) else (x, 2 * h - y)

let actions =
    source
    |> Seq.skip 898
    |> Seq.map (function
        | Rx @"fold along x=(\d+)" [ v ] -> left (int v)
        | Rx @"fold along y=(\d+)" [ h ] -> right (int h)
        | x -> References.unreachable x)
    |> Seq.toList

let fold dots f = dots |> List.map f |> List.distinct

let print dots =
    let (w, _) = dots |> Seq.maxBy fst
    let (_, h) = dots |> Seq.maxBy snd

    let matrix = Array2D.init (h + 1) (w + 1) (fun _ _ -> '.')
    dots |> Seq.iter (fun (x, y) -> matrix[y, x] <- '#')

    [ 0 .. h ] |> List.map (fun i -> matrix[i, *] |> toString)

// 2021/13 [1]: 770
actions |> Seq.take 1 |> Seq.fold fold dots |> List.length
|> References.show date 1

// 2021/13 [2]: the registration letters
let expected =
    [ "####.###..#..#.####.#....###..###..###."
      "#....#..#.#..#.#....#....#..#.#..#.#..#"
      "###..#..#.#..#.###..#....#..#.###..#..#"
      "#....###..#..#.#....#....###..#..#.###."
      "#....#....#..#.#....#....#....#..#.#.#."
      "####.#.....##..####.####.#....###..#..#" ]

let result = actions |> Seq.fold fold dots |> print

if result <> expected then failwith "puzzle 2 rendering mismatch"

printfn "2021/13 [2]: (matches expected registration letters)"
result |> List.iter (fun s -> printfn "%s" s)
