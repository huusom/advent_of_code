#load @"../references.fsx"
open Regex

let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse input =
    input
    |> Seq.map (function
        | Rx @"(\d+)\s+(\d+)" [ a; b ] -> (int a, int b)
        | x -> References.unreachable x)

let solve_1 (l, r) =
    List.zip (List.sort l) (List.sort r) |> List.sumBy (fun (a, b) -> abs (a - b))

let solve_2 (l, r) =
    let r' = List.countBy id r
    l |> List.choose (fun x -> List.tryFind (fst >> (=) x) r') |> List.sumBy (fun (a, b) -> a * b)

let l, r = source |> parse |> Seq.toList |> List.unzip

// 2024/01 [1]: 2970687
solve_1 (l, r) |> References.show date 1

// 2024/01 [2]: 23963899
solve_2 (l, r) |> References.show date 2
