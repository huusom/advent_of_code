#load @"../references.fsx"
open Regex

let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse (rules: (int * int) list, updates: int list list) (s: string) =
    match s with
    | Rx @"(\d+)\|(\d+)" [ a; b ] -> (int a, int b) :: rules, updates
    | s when System.String.IsNullOrWhiteSpace s -> rules, updates
    | s ->
        rules,
        (s.Split ',' |> Array.map int |> Array.toList) :: updates

let isValid (updates: int list) (p0, p1) =
    let tryFind p = List.tryFindIndex ((=) p) updates

    match tryFind p0, tryFind p1 with
    | None, _
    | _, None -> true
    | Some i0, Some i1 -> i0 < i1

let validate rules update = rules |> List.forall (isValid update)

let middle (a: int list) = a[a.Length / 2]

let orderBy rules p0 p1 =
    if List.exists ((=) (p0, p1)) rules then
        -1
    elif List.exists ((=) (p1, p0)) rules then
        1
    else
        0

// sanity: example
let exRules, exUpdates =
    Seq.fold parse ([], [])
    <| seq {
            "47|53"
            "97|13"
            "97|61"
            "97|47"
            "75|29"
            "61|13"
            "75|53"
            "29|13"
            "97|29"
            "53|29"
            "61|53"
            "97|53"
            "61|29"
            "47|13"
            "75|47"
            "97|75"
            "47|61"
            "75|61"
            "47|29"
            "75|13"
            "53|13"
            ""
            "75,47,61,53,29"
            "97,61,53,29,13"
            "75,29,13"
            "75,97,47,61,53"
            "61,13,29"
            "97,13,75,29,47"
        }

if
    exUpdates
    |> List.filter (validate exRules)
    |> List.sumBy middle
    <> 143 then
    failwith "example p1"

if
    exUpdates
    |> List.filter (validate exRules >> not)
    |> List.map (List.sortWith (orderBy exRules))
    |> List.sumBy middle
    <> 123 then
    failwith "example p2"

let rules, updates = Seq.fold parse ([], []) source

// 2024/05 [1]: 6384
updates |> List.filter (validate rules) |> List.sumBy middle |> References.show date 1

// 2024/05 [2]: 5353
updates
|> List.filter (validate rules >> not)
|> List.map (List.sortWith (orderBy rules))
|> List.sumBy middle
|> References.show date 2
