#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let stringify: seq<char> -> System.String = Seq.toArray >> System.String

let sorted input =
    input
    |> Seq.countBy id
    |> Seq.filter (fst >> (<>) '-')
    |> Seq.sortBy fst
    |> Seq.sortByDescending snd
    |> Seq.map fst
    |> Seq.toArray
    |> System.String

let parse =
    function
    | Rx "([a-z-]+)(\d+)\[(.+)\]" [ a; b; c ] -> (a, (int b), c)
    | x -> References.unreachable x

let valid (a: string, _, c: string) = (sorted a).StartsWith c

let rot n =
    function
    | '-' -> ' '
    | c -> char ((((int c) - 97) + n) % 26 + 97)

let find (x: string) (a, b, _) =
    (Seq.map (rot b) a |> stringify).StartsWith x

// 2016/04 [1]: 185371
source
|> Seq.map parse
|> Seq.filter valid
|> Seq.sumBy (fun (_, b, _) -> b)
|> References.show date 1

// 2016/04 [2]: 984
source
|> Seq.map parse
|> Seq.find (find "northpole")
|> (fun (_, n, _) -> n)
|> References.show date 2
