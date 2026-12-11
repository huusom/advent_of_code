#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse (input: string) =
    let n = input.Substring(1) |> int

    match input[0] with
    | 'L' -> -n
    | _ -> n


let click x = if x % 100 = 0 then 1 else 0

// 2025/01 [1]: 1086
source
|> Seq.map parse
|> Seq.scan (+) 50
|> Seq.sumBy click
|> References.show date 1

// 2025/01 [2]: 6268
source
|> Seq.map parse
|> Seq.scan (+) 50
|> Seq.pairwise
|> Seq.sumBy (fun (a, b) -> List.sumBy click [ min a b .. max a b ] - click b)
|> References.show date 2


