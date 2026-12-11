#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

open Regex

let parse =
    function
    | Rx "L(\d+)" [ a ] -> -1, (int a)
    | Rx "R(\d+)" [ a ] -> 1, (int a)
    | x -> References.unreachable x

let source =
    File.textFor date 
    |> split  ','
    |> Seq.map (trim >> parse)

let next (h, (x, y)) (d, s) =
    match (h + d + 4) % 4 with
    | 0 -> 0, (x, y + s)
    | 1 -> 1, (x + s, y)
    | 2 -> 2, (x, y - s)
    | _ -> 3, (x - s, y)

let add (a, b) = (abs a) + (abs b)

let steps state t =
    let n = next state t
    (snd n), n

let route ((x, y), (x', y')) =
    match (x' - x), (y' - y) with
    | 0, dy ->
        [ for j in y .. (sign dy) .. y' do
              (x, j) ]
    | dx, 0 ->
        [ for i in x .. (sign dx) .. x' do
              (i, y) ]
    | x -> References.unreachable x
    |> List.tail

let rec find set =
    function
    | [] -> None
    | hd :: _ when Set.contains hd set -> Some hd
    | hd :: tl -> find (Set.add hd set) tl

let path source =
    source
    |> Seq.mapFold steps (0, (0, 0))
    |> fst
    |> fun s ->
        seq {
            yield (0, 0)
            yield! s
        }
    |> Seq.pairwise
    |> Seq.map route
    |> Seq.concat
    |> Seq.toList
    |> find (Set.ofList [ 0, 0 ])

// 2016/01 [1]: 181
source
|> Seq.fold next (0, (0, 0))
|> snd
|> add
|> References.show date 1 

// 2016/01 [2]: Some 140
source
|> path
|> Option.map add
|> References.show date 2
