#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let parse =
    function
    | Rx @"(\d+)-(\d+)" [ a; b ] -> Some(uint32 a, uint32 b)
    | _ -> None

let rec reduce pairs =
    let rec eval =
        function
        | (a, b) :: (c, d) :: [] when (b + 1u) >= c -> [ a, (max b d) ]
        | (a, b) :: (c, d) :: tl when (b + 1u) >= c -> (a, (max b d)) :: (eval tl)
        | hd :: tl -> hd :: (eval tl)
        | one -> one

    let pairs' = pairs |> eval

    if pairs'.Length = pairs.Length then
        pairs' |> List.take(pairs'.Length - 1)
    else
        reduce pairs'

let ranges =
    source
    |> Seq.choose parse
    |> Seq.sortBy fst
    |> Seq.toList
    |> reduce

// 2016/20 [1]: 14975795
ranges |> List.head |> snd |> (+) 1u |> References.show date 1

// 2016/20 [2]: 101
ranges
|> List.reduce (fun (c, m) (a, b) -> (c + a - m - 1u, b))
|> fst
|> References.show date 2
