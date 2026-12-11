#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let folder groups line =
    match groups with
    | _ when line = "" -> Set.empty :: groups
    | group :: rest -> (line |> Set.ofSeq |> Set.union group) :: rest
    | [] -> Set.empty :: []

let add groups line =
    match groups with
    | _ when line = "" -> [] :: groups
    | group :: rest -> (line :: group) :: rest
    | [] -> []

let count group =
    let l = List.length group

    group
    |> String.concat ""
    |> Seq.countBy id
    |> Seq.filter (fun (_, x) -> x = l)
    |> Seq.length

// 2020/06 [1]: 6782
source
|> Seq.fold folder [ Set.empty ]
|> Seq.map Set.count
|> Seq.sum
|> References.show date 1

// 2020/06 [2]: 3596
source |> Seq.fold add [ [] ] |> Seq.map count |> Seq.sum
|> References.show date 2
