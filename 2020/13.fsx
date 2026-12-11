#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.toArray

let (|Int|_|) (s: string) =
    match System.Int32.TryParse(s) with
    | true, v -> Some v
    | _ -> None

let solve_1 (input: string array) =
    let bus = int input[0]

    input[1]
    |> split ','
    |> Seq.choose (function
        | Int x -> Some x
        | _ -> None)
    |> List.ofSeq
    |> List.map (fun x -> x, x - bus % x)
    |> List.minBy snd
    |> fun (a, b) -> a * b

let departures input =
    input
    |> split ','
    |> Array.mapi (fun i ->
        function
        | "x" -> None
        | bus -> Some(int64 bus, int64 i))
    |> Seq.choose id
    |> List.ofSeq

let solve_2 (ts, step) (bus, i) =
    let ts' =
        Seq.initInfinite (int64 >> ((*) step) >> ((+) ts))
        |> Seq.find (fun t -> (t + i) % bus = 0L)

    ts', step * bus

// 2020/13 [1]: 3246
solve_1 source |> References.show date 1

// 2020/13 [2]: 1010182346291467L
source[1]
|> departures
|> List.fold solve_2 (0L, 1L)
|> fst
|> References.show date 2
