#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse input =
    input |> array2D |> Array2D.map (fun (c: char) -> int c - 48)

let visible (forest: int [,]) (r, c) =
    let t = forest[r, c]
    let f = Array.exists (fun i -> i >= t)

    seq {
        yield forest[r, .. (c - 1)]
        yield forest[r, (c + 1) ..]
        yield forest[.. (r - 1), c]
        yield forest[(r + 1) .., c]
    }
    |> Seq.map f
    |> Seq.reduce (&&)
    |> (function
        | true -> 0
        | _ -> 1)

let scenic (forest: int [,]) (r, c) =
    let t = forest[r, c]

    let f s =
        match Seq.tryFindIndex (fun t' -> t' >= t) s with
        | None -> Seq.length s
        | Some i -> i + 1

    seq {
        yield forest[r, .. (c - 1)] |> Array.rev
        yield forest[.. (r - 1), c] |> Array.rev
        yield forest[(r + 1) .., c]
        yield forest[r, (c + 1) ..]
    }
    |> Seq.map f
    |> Seq.reduce (*)

let eval f g forest =
    let h = Array2D.length1 forest - 1
    let w = Array2D.length2 forest - 1

    seq {
        for r in 0 .. h do
            for c in 0 .. w -> f forest (r, c)
    }
    |> g

// sanity: example
let ex =
    [ "30373"; "25512"; "65332"; "33549"; "35390" ] |> parse

if eval visible Seq.sum ex <> 21 then
    failwith "example p1 wrong"

if eval scenic Seq.max ex <> 8 then
    failwith "example p2 wrong"

// 2022/08 [1]: 1538
source |> parse |> eval visible Seq.sum |> References.show date 1

// 2022/08 [2]: 496125
source |> parse |> eval scenic Seq.max |> References.show date 2
