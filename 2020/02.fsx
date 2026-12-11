#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

open Regex
open System.Text.RegularExpressions

let source =
    File.linesFor date
    |> Seq.filter (System.String.IsNullOrEmpty >> not)

let mapping =
    function
    | Rx @"(\d+)-(\d+) ([a-z]): (.*\3.*)" [ a; b; c; d ] -> Some(int a, int b, c, d)
    | _ -> None

let isvalid_1 (a, b, c, d) =
    let count = Regex.Matches(d, c).Count
    count >= a && count <= b

let isvalid_2 (a, b, c, d: string) =
    let a' = d[a - 1].ToString() = c
    let b' = d[b - 1].ToString() = c
    (a' || b') && (a' <> b')

// 2020/02 [1]: 542
source |> Seq.choose mapping |> Seq.filter isvalid_1 |> Seq.length
|> References.show date 1

// 2020/02 [2]: 360
source |> Seq.choose mapping |> Seq.filter isvalid_2 |> Seq.length
|> References.show date 2
