#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse input =
    input
    |> Seq.map (fun (line: string) -> line.Split ' ' |> Seq.map int |> Seq.toList)

let reduce input = input |> List.pairwise |> List.map (fun (a, b) -> b - a)

let rec nextR row =
    if List.forall ((=) 0) row then
        0
    else
        List.last row + nextR(reduce row)

let rec nextL row =
    if List.forall ((=) 0) row then
        0
    else
        List.head row - nextL(reduce row)

// sanity: example
let ex = [ "0 3 6 9 12 15"; "1 3 6 10 15 21"; "10 13 16 21 30 45" ]

if ex |> parse |> Seq.sumBy nextR <> 114 then
    failwith "example p1 wrong"

if ex |> parse |> Seq.sumBy nextL <> 2 then
    failwith "example p2 wrong"

// 2023/09 [1]
source |> parse |> Seq.sumBy nextR |> References.show date 1

// 2023/09 [2]
source |> parse |> Seq.sumBy nextL |> References.show date 2
