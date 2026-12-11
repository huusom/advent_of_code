#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let (|Int|_|) str =
    match System.Int32.TryParse(str: string) with
    | (false, _) -> None
    | (_, v) -> Some v

let (|Names|_|) (str: string) =
    str.Split(',') |> Seq.map (fun s -> s.Trim()) |> List.ofSeq |> Some

let parse =
    function
    | Rx @"^([a-z]+) \((\d+)\)$" [ tower; Int weight ] -> Some(tower, (weight, []))
    | Rx @"^([a-z]+) \((\d+)\) -> (.*)$" [ tower; Int weight; Names names ] ->
        Some(tower, (weight, names))
    | _ -> None

let towers = source |> Seq.choose parse |> Map.ofSeq

let parent towers name =
    towers
    |> Map.toSeq
    |> Seq.tryFind (fun (k, (_, v)) -> List.contains name v)
    |> Option.map fst

let rec root towers name =
    match parent towers name with
    | None -> name
    | Some p -> root towers p

let rec weight towers name =
    let w, children = Map.find name towers
    w + (List.sumBy (weight towers) children)

let children towers name = Map.find name towers |> snd

let getOdd weights =
    weights
    |> List.partition (fun (_, w) -> w = snd weights.Head)
    |> function
        | [ x ], _ -> Some x
        | _, [ x ] -> Some x
        | _ -> None

let start = towers.Keys |> Seq.find (parent towers >> Option.isNone)

// 2017/07 [1]: bpvhwhh
root towers "zikfenq" |> References.show date 1

// 2017/07 [2]: descend into the odd-weight child; when a node's children
// are all balanced the node itself has the wrong recorded weight.
let rec search towers start =
    let kids = children towers start |> List.map (fun n -> n, weight towers n)

    match getOdd kids with
    | None -> None
    | Some(n, oddW) ->
        let okW = kids |> List.filter (fst >> ((<>) n)) |> List.head |> snd

        match search towers n with
        | Some _ as deeper -> deeper
        | None -> Some(n, oddW, okW)

let answer2 =
    match search towers start with
    | Some(n, oddW, okW) ->
        let own, _ = Map.find n towers
        own + okW - oddW
    | None -> References.unreachable "no imbalance found"

answer2 |> References.show date 2
