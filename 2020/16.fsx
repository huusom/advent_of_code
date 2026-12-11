#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.toArray

open Regex

let to_set x y = seq { int x .. int y } |> Set.ofSeq

let parse_fields =
    function
    | Rx @"([\w ]+): (\d+)-(\d+) or (\d+)-(\d+)" [ n; x1; y1; x2; y2 ] ->
        n, Set.union (to_set x1 y1) (to_set x2 y2)
    | x -> References.unreachable x

let get_fields input = Seq.map parse_fields input
let get_ticket input = input |> split ',' |> Array.map int
let get_nearby input = Array.map get_ticket input
let exists set n = Set.contains n set

let source_fields = get_fields source.[0..19]
let source_ticket = get_ticket source.[22]
let source_nearby = get_nearby source.[25..]
let source_all = source_fields |> Seq.map snd |> Set.unionMany

let find fields f =
    fields |> Seq.filter (fun (_, s) -> exists s f) |> Seq.map fst |> Set.ofSeq

let get_mappings nearby fields all =
    nearby
    |> Seq.filter (Array.forall (exists all))
    |> Seq.transpose
    |> Seq.map (Seq.map (find fields))
    |> Seq.map Set.intersectMany
    |> Seq.toArray

// resolve position -> field by eliminating assigned names
let rec fix mapping =
    let assigned =
        mapping |> Array.filter (Set.count >> ((=) 1)) |> Array.collect Set.toArray |> Set.ofArray

    let mapping' =
        mapping |> Array.map (fun s -> if Set.count s = 1 then s else Set.difference s assigned)

    if mapping' = mapping then mapping else fix mapping'

// 2020/16 [1]: 19070
source_nearby
|> Seq.concat
|> Seq.filter (exists source_all >> not)
|> Seq.sum
|> References.show date 1

// 2020/16 [2]: product of the "departure" fields on my ticket
let mapping = get_mappings source_nearby source_fields source_all |> fix

Array.map2 (fun names v -> names, v) mapping source_ticket
|> Array.filter (fun (names, _) -> names |> Set.exists (fun n -> n.StartsWith "departure"))
|> Array.map (fun (_, v) -> int64 v)
|> Array.reduce (*)
|> References.show date 2

