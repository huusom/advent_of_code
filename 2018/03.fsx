#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let (|Int|_|) input =
    match System.Int32.TryParse(input: string) with
    | true, i -> Some i
    | _ -> None

let parse =
    function
    | Rx @"#(\d+) @ (\d+),(\d+): (\d+)x(\d+)" [ Int i; Int x; Int y; Int w; Int h ] ->
        (i, [ for x' in x .. (x + w - 1) do
                  for y' in y .. (y + h - 1) -> x', y' ])
    | x -> References.unreachable x

let claims = source |> Seq.map parse |> Map.ofSeq

let fold (dict: System.Collections.Generic.Dictionary<int * int, int list>) (i, coords) =
    for l in coords do
        if dict.ContainsKey l then
            dict[l] <- i :: dict[l]
        else
            dict.Add(l, [ i ])

    dict

let canvas =
    claims
    |> Map.toSeq
    |> Seq.fold fold (System.Collections.Generic.Dictionary<int * int, int list>())

// 2018/03 [1]: 113966
canvas
|> Seq.sumBy (function
    | KeyValue(_, [ _ ]) -> 0
    | _ -> 1)
|> References.show date 1

// 2018/03 [2]: 235
canvas
|> Seq.choose (function
    | KeyValue(_, [ i ]) -> Some(i)
    | _ -> None)
|> Seq.countBy id
|> Seq.filter (fun (i, c) -> Map.find i claims |> List.length = c)
|> Seq.head
|> fst
|> References.show date 2
