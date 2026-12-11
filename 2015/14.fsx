#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let dist time (n, s, t, r) =
    match Arith.div time (t + r) with
    | (c, 0) -> n, c * s * t
    | (c, r) -> n, c * s * t + (min r t) * s

let parse =
    function
    | Rx "(\w+) can fly (\d+) km/s for (\d+) seconds, but then must rest for (\d+) seconds." [ n; s; t; r ] ->
        n, (int s), (int t), (int r)
    | x -> failwithf "Huh: '%s'" x

let score points name =
    match Map.tryFind name points with
    | None -> Map.add name 1 points
    | Some p -> Map.add name (p + 1) points

let first reindeers time =
    reindeers
    |> Seq.map (dist time)
    |> Seq.groupBy snd
    |> Seq.maxBy fst
    |> snd
    |> Seq.map fst

let reindeers = source |> Seq.map parse


// puzzle: 1
// answer: 2655
reindeers
|> Seq.map (dist 2503)
|> Seq.maxBy snd
|> snd
|> References.show date 1

// puzzle: 2
// answer: 1059
seq { 1..2503 }
|> Seq.collect (first reindeers)
|> Seq.fold (score) Map.empty
|> Map.toSeq
|> Seq.maxBy snd
|> snd
|> References.show date 2
