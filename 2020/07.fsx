#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open System.Text.RegularExpressions

let rx = Regex @"(\d+) (\w+ \w+) bags?"

let create_rule (line: string) =
    let name = splitAt (line.IndexOf(' ', line.IndexOf(' ') + 1)) line |> fst

    let system =
        rx.Matches(line)
        |> Seq.map (fun m -> m.Groups[2].Value, int m.Groups[1].Value)
        |> Map.ofSeq

    name, system

let lookup rules name =
    rules |> Seq.filter (snd >> Map.containsKey name) |> Seq.map fst

let rec find rules name =
    let names = lookup rules name
    names |> Seq.map (find rules) |> Seq.concat |> Seq.append names |> Seq.distinct

let rec calc (rules: Map<string, Map<string, int>>) (name, value) =
    match Map.tryFind name rules with
    | None -> [ value ]
    | Some children when children = Map.empty -> [ value ]
    | Some children ->
        let tl =
            children
            |> Map.toSeq
            |> Seq.map (calc rules)
            |> Seq.concat
            |> Seq.map ((*) value)
            |> Seq.toList

        value :: tl

// 2020/07 [1]: 197
let rules1 = source |> Seq.map create_rule
find rules1 "shiny gold" |> Seq.length |> References.show date 1

// 2020/07 [2]: 85324
let rules2 = source |> Seq.map create_rule |> Map.ofSeq
calc rules2 ("shiny gold", 1) |> List.tail |> List.sum |> References.show date 2
