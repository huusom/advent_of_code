#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let parse input =
    let tokenize =
        function
        | Rx @"(\d+)-(\d+),(\d+)-(\d+)" [ a; b; c; d ] -> (int a, int b), (int c, int d)
        | x -> References.unreachable x

    let setify ((a, b), (c, d)) = Set.ofList [ a..b ], Set.ofList [ c..d ]

    input |> Seq.map tokenize |> Seq.map setify

let solve_1 (s1, s2) = Set.isSubset s1 s2 || Set.isSubset s2 s1
let solve_2 (s1, s2) = Set.intersect s1 s2 |> Seq.isEmpty |> not

// sanity: example
let ex =
    [ "2-4,6-8"; "2-3,4-5"; "5-7,7-9"; "2-8,3-7"; "6-6,4-6"; "2-6,4-8" ]

if (ex |> parse |> Seq.filter solve_1 |> Seq.length) <> 2 then
    failwith "example p1 wrong"

if (ex |> parse |> Seq.filter solve_2 |> Seq.length) <> 4 then
    failwith "example p2 wrong"

// 2022/04 [1]: 466
source |> parse |> Seq.filter solve_1 |> Seq.length |> References.show date 1

// 2022/04 [2]: 865
source |> parse |> Seq.filter solve_2 |> Seq.length |> References.show date 2
