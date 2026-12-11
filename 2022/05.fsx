#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = System.IO.File.ReadAllText(File.validate date)

open Regex

let (|Int|_|) (s: string) =
    match System.Int32.TryParse(s) with
    | true, v -> Some v
    | _ -> None

let to_crates (input: string) =
    input.Split('\n')
    |> Seq.takeWhile (fun l -> l <> "")
    |> Seq.transpose
    |> Seq.filter (Seq.last >> System.Char.IsNumber)
    |> Seq.map (Seq.skipWhile ((=) ' '))
    |> Seq.map (Seq.rev >> System.Collections.Generic.Stack)
    |> Seq.toArray

let to_moves =
    function
    | Rx @"move (\d+) from (\d+) to (\d+)" [ n; f; t ] -> (int n), (int f), (int t)
    | x -> References.unreachable x

let run mover (input: string) =
    input.Split('\n')
    |> Seq.skipWhile (fun l -> l <> "")
    |> Seq.filter (fun l -> l <> "")
    |> Seq.map to_moves
    |> Seq.fold mover (to_crates input)
    |> Array.map Seq.head
    |> toString

let crateMover_9000 (crates: System.Collections.Generic.Stack<_> []) (n, f, t) =
    for _ in 1 .. n do
        let c = crates[f - 1].Pop()
        crates[t - 1].Push c

    crates

let crateMover_9001 (crates: System.Collections.Generic.Stack<_> []) (n, f, t) =
    List.init n (fun _ -> crates[f - 1].Pop())
    |> List.rev
    |> List.iter (crates[t - 1].Push)

    crates

// sanity: example
let ex =
    "    [D]    \n[N] [C]    \n[Z] [M] [P]\n 1   2   3 \n\nmove 1 from 2 to 1\nmove 3 from 1 to 3\nmove 2 from 2 to 1\nmove 1 from 1 to 2"

if run crateMover_9000 ex <> "CMZ" then
    failwith "example p1 wrong"

if run crateMover_9001 ex <> "MCD" then
    failwith "example p2 wrong"

// 2022/05 [1]: CNSZFDVLJ
run crateMover_9000 source |> References.show date 1

// 2022/05 [2]: QNDWLMGNS
run crateMover_9001 source |> References.show date 2
