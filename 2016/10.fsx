#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

type Bot =
    { Values: int list
      Low: string
      High: string }

let empty = { Values = []; Low = ""; High = "" }
let insert b v = { b with Values = v :: b.Values }

let add b v map =
    match Map.tryFind b map with
    | None -> Map.add b (insert empty v) map
    | Some b' -> Map.add b (insert b' v) map

let set b l h map =
    match Map.tryFind b map with
    | None -> Map.add b { empty with Low = l; High = h } map
    | Some b' -> Map.add b { b' with Low = l; High = h } map

let parse map =
    function
    | Rx @"value (\d+) goes to (\w+ \d+)" [ v; b ] -> add b (int v) map
    | Rx @"(\w+ \d+) gives low to (\w+ \d+) and high to (\w+ \d+)" [ b; l; h ] -> set b l h map
    | x -> References.unreachable x

let rec eval stop map =
    match
        Map.tryFindKey
            (fun (n: string) b -> (n.StartsWith "bot") && (b.Values.Length = 2))
            map
    with
    | None -> map
    | Some n ->
        let b = Map.find n map
        stop (n, b)

        map
        |> add b.Low (List.min b.Values)
        |> add b.High (List.max b.Values)
        |> Map.add n { b with Values = [] }
        |> eval stop

let run () = source |> Seq.fold parse Map.empty |> eval ignore

// 2016/10 [1]: bot 181
// find the bot that handles 17 & 61
let mutable found = ""

let stop1 (n: string, b: Bot) =
    if b.Values = [ 61; 17 ] then found <- n

source
|> Seq.fold parse Map.empty
|> eval stop1
|> ignore

found |> References.show date 1

// 2016/10 [2]: 12567
let output = run ()

[ "output 0"; "output 1"; "output 2" ]
|> List.collect (fun k -> (Map.find k output).Values)
|> List.reduce (*)
|> References.show date 2
