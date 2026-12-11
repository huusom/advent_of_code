#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.map int |> Set.ofSeq

let prep input =
    let m = Seq.max input

    seq {
        yield 0
        yield m + 3
        yield! input
    }
    |> Seq.sort

let diffs input = input |> Seq.pairwise |> Seq.map (fun (a, b) -> b - a)

let to_string input = input |> Seq.map string |> String.concat ""

let to_array str =
    System.Text.RegularExpressions.Regex.Split(str, "3+")
    |> Seq.filter (System.String.IsNullOrEmpty >> not)

let to_int64 =
    function
    | "1111" -> 7L
    | "111" -> 4L
    | "11" -> 2L
    | _ -> 1L

// 2020/10 [1]: 2210
source
|> prep
|> diffs
|> Seq.countBy id
|> Seq.map snd
|> Seq.reduce (*)
|> References.show date 1

// 2020/10 [2]: 7086739046912L
source
|> prep
|> diffs
|> to_string
|> to_array
|> Seq.map to_int64
|> Seq.reduce (*)
|> References.show date 2
