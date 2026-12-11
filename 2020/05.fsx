#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let upper (x, y) =
    let h = (y - x + 1) / 2
    (x + h, y)

let lower (x, y) =
    let h = (y - x) / 2
    (x, x + h)

let divide (r, c) =
    function
    | 'F' -> lower r, c
    | 'B' -> upper r, c
    | 'R' -> r, upper c
    | _ -> r, lower c

let seat_id line =
    Seq.scan divide ((0, 127), (0, 7)) line
    |> Seq.toList
    |> Seq.last
    |> fun x -> (x |> fst |> fst) * 8 + (x |> snd |> snd)

// 2020/05 [1]: 947
source |> Seq.map seat_id |> Seq.max |> References.show date 1

// 2020/05 [2]: 636
let seats = source |> Seq.map seat_id |> Seq.sort |> Set.ofSeq

[ 0 .. seats.Count ]
|> List.filter (fun i -> Set.contains i seats |> not)
|> List.last
|> References.show date 2
