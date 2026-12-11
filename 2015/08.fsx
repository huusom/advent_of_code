#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let replace = Regex.replace @"\\x[a-f0-9][a-f0-9]|\\""|\\\\" "_"

let count_1 line =
    let l2 = replace line |> String.length
    l2 - 2

let count_2 (line: string) =
    line.Replace("\\", "\\\\").Replace("\"", "\\\"") |> String.length |> (+) 2

let sum_length = source |> Seq.sumBy String.length

// puzzle: 1
// answer: 1371
sum_length - (source |> Seq.sumBy count_1) |> References.show date 1

// puzzle: 1
// answer: 2117
(source |> Seq.sumBy count_2) - sum_length |> References.show date 2
