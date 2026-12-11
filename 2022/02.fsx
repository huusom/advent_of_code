#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

type Game =
    | Rock
    | Paper
    | Scissors

let parse input =
    let map =
        function
        | "A"
        | "X" -> Rock
        | "B"
        | "Y" -> Paper
        | _ -> Scissors

    match input with
    | Rx "(\w) (\w)" [ i; j ] -> (map i), (map j)
    | x -> References.unreachable x

let value =
    function
    | Rock -> 1
    | Paper -> 2
    | Scissors -> 3

let score game =
    (match game with
     | Rock, Paper -> 6
     | Paper, Scissors -> 6
     | Scissors, Rock -> 6
     | a, b when a = b -> 3
     | _ -> 0)
    + value (snd game)

// re-interpret second column: X lose, Y draw, Z win
let errata game =
    match game with
    | other, Paper -> other, other
    | Rock, Rock -> Rock, Scissors
    | Paper, Rock -> Paper, Rock
    | Scissors, Rock -> Scissors, Paper
    | Rock, Scissors -> Rock, Paper
    | Paper, Scissors -> Paper, Scissors
    | Scissors, Scissors -> Scissors, Rock

let total f = source |> Seq.map (parse >> f) |> Seq.sumBy score

// sanity: example A Y / B X / C Z -> 8 and 9
let exScore f =
    [ "A Y"; "B X"; "C Z" ]
    |> Seq.map (parse >> f)
    |> Seq.sumBy score

if exScore id <> 15 then
    failwithf "example p1 = %d" (exScore id)

// example part 2: 4 + 1 + 7 = 12
if exScore errata <> 12 then
    failwithf "example p2 = %d" (exScore errata)

// 2022/02 [1]: 13009
total id |> References.show date 1

// 2022/02 [2]: 10398
total errata |> References.show date 2
