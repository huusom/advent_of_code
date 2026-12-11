#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let update table =
    function
    | [| k; v |] when Map.containsKey k table -> Map.add k (v :: Map.find k table) table
    | [| k; v |] -> Map.add k [ v ] table
    | x -> References.unreachable x

let parse input =
    let tokens =
        input
        |> Seq.map (fun (s: string) -> s.Trim().Split('-') |> Array.map (fun t -> t.Trim()))

    let table = tokens |> Seq.fold update Map.empty
    tokens |> Seq.map Array.rev |> Seq.fold update table

let source = File.linesFor date |> parse

let is_lower (s: string) = s = s.ToLower()

let traverse blocked table =
    let q =
        Map.find "start" table
        |> List.map (fun h -> h :: [ "start" ])
        |> System.Collections.Generic.Queue

    let mutable r = 0

    while q.Count > 0 do
        let path = q.Dequeue()

        for cave in Map.find (List.head path) table do
            match cave with
            | "start" -> ()
            | "end" when not (blocked cave path) -> r <- r + 1
            | _ when is_lower cave && blocked cave path -> ()
            | _ -> q.Enqueue(cave :: path)

    r

let blocked cave path =
    let counts =
        path
        |> List.filter is_lower
        |> List.countBy id
        |> List.filter (function
            | (_, c) -> c >= 2)

    match counts with
    | [] -> false
    | [ c, 2 ] when c <> cave -> false
    | _ -> true

// sanity: worked example
let example =
    parse
        [ "start-A"; "start-b"; "A-c"; "A-b"; "b-d"; "A-end"; "b-end" ]

if traverse blocked example <> 36 then failwith "example failed"

// 2021/12 [1]: 4792
source |> traverse List.contains |> References.show date 1

// 2021/12 [2]: 133360
source |> traverse blocked |> References.show date 2
