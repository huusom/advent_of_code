#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let template input = input |> Seq.head

let rules input =
    input
    |> Seq.skip 2
    |> Seq.map (function
        | Rx @"(\w)(\w) -> (\w)" [ a; b; c ] -> (char a, char b), char c
        | x -> References.unreachable x)
    |> Map.ofSeq

let update k v =
    Map.change k (function
        | None -> Some v
        | Some n -> Some(n + v))

let insert rules (step, acc) (a, b) (n: int64) =
    let c = Map.find (a, b) rules

    let s' = step |> update (a, c) n |> update (c, b) n |> update (a, b) -n
    let a' = acc |> update c n
    s', a'

let expand rules (step, acc) = step |> Map.fold (insert rules) (step, acc)

let weights input =
    input |> Seq.countBy id |> Seq.map (fun (k, v) -> k, int64 v) |> Map.ofSeq

let init input = input |> template |> Seq.pairwise |> weights
let acc input = input |> template |> weights

let count steps =
    let r = rules source
    let a = acc source
    let i = init source
    [ 1 .. steps ] |> Seq.fold (fun s _ -> expand r s) (i, a) |> snd |> Map.values

// 2021/14 [1]: 2703L
let v1 = count 10
Seq.max v1 - Seq.min v1 |> References.show date 1

// 2021/14 [2]: 2984946368465L
let v2 = count 40
Seq.max v2 - Seq.min v2 |> References.show date 2
