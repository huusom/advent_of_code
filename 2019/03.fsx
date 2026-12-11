#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let steps move =
    match splitAt 1 move with
    | ("R", num) ->
        seq {
            for _ in 1 .. (int num) do
                (1, 0)
        }
    | ("D", num) ->
        seq {
            for _ in 1 .. (int num) do
                (0, -1)
        }
    | ("L", num) ->
        seq {
            for _ in 1 .. (int num) do
                (-1, 0)
        }
    | ("U", num) ->
        seq {
            for _ in 1 .. (int num) do
                (0, 1)
        }
    | _ -> Seq.empty

let forward tokens =
    tokens
    |> Seq.collect steps
    |> Seq.scan (fun (a, b) (c, d) -> (a + c, b + d)) (0, 0)
    |> Seq.tail

let tokenize = split ','

let intersect a b =
    let a' = Set.ofSeq a
    let b' = Set.ofSeq b
    Set.intersect a' b'

let first a b =
    intersect a b |> Seq.map (fun (x, y) -> abs x + abs y) |> Seq.min

let second a b =
    let count c = 2 + (Seq.findIndex ((=) c) a) + (Seq.findIndex ((=) c) b)
    intersect a b |> Seq.map count |> Seq.min

let lines = source |> Seq.toArray

let l1 = lines[0] |> tokenize |> forward
let l2 = lines[1] |> tokenize |> forward

// 2019/03 [1]: 1626
first l1 l2 |> References.show date 1

// 2019/03 [2]: 27330
second l1 l2 |> References.show date 2
