#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let source = File.textFor date

let count input =
    input |> Regex.matches @"(-?\d+)" |> Seq.sumBy (fun m -> int m.Value)

// puzzle: 1
// answer: 119433
source |> count |> References.show date 1

open System.Text.Json

let red (e: JsonElement) =
    e.EnumerateObject()
    |> Seq.exists (function
        | p when p.Value.ValueKind = JsonValueKind.String -> p.Value.GetString() = "red"
        | _ -> false)

let rec count_element (e: JsonElement) =
    match e.ValueKind with
    | JsonValueKind.Object when red e -> 0
    | JsonValueKind.Object -> e.EnumerateObject() |> Seq.sumBy (fun p -> p.Value |> count_element)
    | JsonValueKind.Array -> e.EnumerateArray() |> Seq.sumBy count_element
    | JsonValueKind.Number -> e.GetInt32()
    | _ -> 0

// puzzle: 2
// answer: 68466
source
|> JsonDocument.Parse
|> fun d -> d.RootElement |> count_element |> References.show date 2
