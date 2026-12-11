#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

open Regex

let parse =
    function
    | Rx @"(\d+),(\d+) -> (\d+),(\d+)" [ x1; y1; x2; y2 ] -> (int x1, int y1), (int x2, int y2)
    | x -> References.unreachable x

let source =
    File.linesFor date
    |> Seq.choose (fun line ->
        match line with
        | "" -> None
        | _ -> Some(parse line))

let lines =
    function
    | (x1, y1), (x2, y2) when x1 = x2 ->
        seq {
            for y3 in y1 .. (sign (y2 - y1)) .. y2 do
                (x1, y3)
        }
    | (x1, y1), (x2, y2) when y1 = y2 ->
        seq {
            for x3 in x1 .. (sign (x2 - x1)) .. x2 do
                (x3, y1)
        }
    | _ -> Seq.empty

let lines_with_diags =
    function
    | (x1, y1), (x2, y2) when x1 = x2 ->
        seq {
            for y3 in y1 .. (sign (y2 - y1)) .. y2 do
                (x1, y3)
        }
    | (x1, y1), (x2, y2) when y1 = y2 ->
        seq {
            for x3 in x1 .. (sign (x2 - x1)) .. x2 do
                (x3, y1)
        }
    | (x1, y1), (x2, y2) when abs (x2 - x1) = abs (y2 - y1) ->
        let s = abs (x2 - x1)
        let dx = sign (x2 - x1)
        let dy = sign (y2 - y1)

        seq {
            for i in 0 .. s do
                (x1 + i * dx, y1 + i * dy)
        }
    | _ -> Seq.empty

let count_overlap f source =
    source
    |> Seq.map f
    |> Seq.concat
    |> Seq.countBy id
    |> Seq.filter (snd >> ((<>) 1))
    |> Seq.length

// sanity: worked example
let test =
    [ "0,9 -> 5,9"; "8,0 -> 0,8"; "9,4 -> 3,4"; "2,2 -> 2,1"; "7,0 -> 7,4"
      "6,4 -> 2,0"; "0,9 -> 2,9"; "3,4 -> 1,4"; "0,0 -> 8,8"; "5,5 -> 8,2" ]
    |> List.map parse

if count_overlap lines test <> 5 then failwith "test 1 failed"
if count_overlap lines_with_diags test <> 12 then failwith "test 2 failed"

// 2021/05 [1]: 5092
count_overlap lines source |> References.show date 1

// 2021/05 [2]: 20484
count_overlap lines_with_diags source |> References.show date 2
