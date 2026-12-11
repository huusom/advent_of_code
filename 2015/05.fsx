#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let is_nice_1 line =
    matches "[aeiou]" line |> Seq.length >= 3
    && matches @"(\w)\1" line |> Seq.isEmpty |> not
    && matches "(ab|cd|pq|xy)" line |> Seq.isEmpty

let is_nice_2 (line: string) =
    matches @"(\w\w)\w*\1" line |> Seq.isEmpty |> not
    && matches @"(\w)\w\1" line |> Seq.isEmpty |> not

// puzzle: 1
// answer: 236
source |> Seq.filter is_nice_1 |> Seq.length |> References.show date 1

// puzzle: 2
// answer: 51
source |> Seq.filter is_nice_2 |> Seq.length |> References.show date 2
