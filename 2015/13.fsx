#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date 

open Regex

let parse =
    function
    | Rx "(\w+) would lose (\d+) happiness units by sitting next to (\w+)."
      [ a; h; b ] -> ((a, b), -(int h))
    | Rx "(\w+) would gain (\d+) happiness units by sitting next to (\w+)."
      [ a; h; b ] -> ((a, b), (int h))
    | x -> failwithf "Huh: %s ?" x

let table input =
    input
    |> Seq.map parse
    |> Map.ofSeq

let cost m (a, b) =
    let x = Map.tryFind (a, b) m |> Option.defaultValue 0
    let y = Map.tryFind (b, a) m |> Option.defaultValue 0
    x + y

let happiness f guests =
    ((List.head guests), (List.last guests)) :: (List.pairwise guests)
    |> List.map f
    |> List.sum

let persons table =
    table
    |> Map.toSeq
    |> Seq.map (fst >> fst)
    |> Seq.distinct
    |> Seq.toList

let calc persons table =
    persons
    |> Arith.permutations
    |> Seq.map (happiness (cost table))
    |> Seq.max


let t = table source
let p = persons t

// puzzle: 1
// answer: 618 
calc p t 
|> References.show date 1

// puzzle: 2
// answer: 601
calc ("Me" :: p) t 
|> References.show date 2