#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

open System.Text.RegularExpressions

let calc (stack, score) token =
    let n = List.tryHead stack |> Option.defaultValue 0

    match token with
    | '{' -> n + 1 :: stack, score + n
    | '}' -> List.tail stack, score
    | _ -> stack, score

let remove (rx: Regex) input = rx.Replace(input, "")

let sum (rx: Regex) input = [ for m in rx.Matches input -> m.Value.Length - 2 ]

// 2017/09 [1]: 14204
source
|> remove (Regex @"!.")
|> remove (Regex "<[^>]*>")
|> Seq.fold calc ([ 1 ], 0)
|> snd
|> References.show date 1

// 2017/09 [2]: 6622
source |> remove (Regex @"!.") |> sum (Regex "<[^>]*>") |> List.sum
|> References.show date 2
