#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

open Regex

let parser =
    function
    | Rx @"(forward) (\d+)" [ d; a ] -> d, int a
    | Rx @"(down) (\d+)" [ d; a ] -> d, int a
    | Rx @"(up) (\d+)" [ d; a ] -> d, int a
    | s -> References.unreachable s

let source =
    File.linesFor date
    |> Seq.choose (fun line ->
        match line with
        | "" -> None
        | _ -> Some(parser line))

let navigate (x, y) =
    function
    | ("forward", a) -> x + a, y
    | ("down", a) -> x, y + a
    | ("up", a) -> x, y - a
    | s -> References.unreachable s

let navigateWithAim (x, y, a) =
    function
    | ("forward", v) -> x + v, y + v * a, a
    | ("down", v) -> x, y, a + v
    | ("up", v) -> x, y, a - v
    | s -> References.unreachable s

// 2021/02 [1]: 1962940
source |> Seq.fold navigate (0, 0) |> fun (x, y) -> x * y
|> References.show date 1

// 2021/02 [2]: 1813664422
source |> Seq.fold navigateWithAim (0, 0, 0) |> fun (x, y, _) -> x * y
|> References.show date 2
