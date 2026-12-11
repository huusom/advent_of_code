#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let input = File.textFor date

let init input = input |> split ' ' |> Array.map int

let next state =
    let bank = Array.findIndex ((=) (Array.max state)) state
    let blocks = state[bank] - 1
    state[bank] <- 0

    for i in (bank + 1) .. (bank + 1 + blocks) do
        let b = i % state.Length
        state[b] <- state[b] + 1

    Array.copy state

type H = System.Collections.Generic.HashSet<int>

let hash (state: int[]) =
    state |> Array.fold (fun acc x -> acc * 31 + x) 17

let contains (h: H) state = state |> hash |> h.Contains

let add (h: H) state = state |> hash |> h.Add |> ignore

let loop history state =
    if contains history state || history.Count > 10000000 then
        None
    else
        add history state |> ignore
        Some(1, next state)

// sanity check on the example: cycle length should be 4
let rec cycleLength seen steps state =
    let h = hash state

    match Map.tryFind h seen with
    | Some first -> steps - first
    | None -> cycleLength (Map.add h steps seen) (steps + 1) (next state)

if cycleLength Map.empty 0 ("0 2 7 0" |> init) <> 4 then
    failwith "sample cycle-length sanity check failed"

// 2017/06 [1]: 11137
input
|> splitRemoveEmpty '\t'
|> Array.map int
|> Seq.unfold (loop (H()))
|> Seq.sum
|> References.show date 1

// 2017/06 [2]: cycle length once a state repeats
cycleLength Map.empty 0 (input |> splitRemoveEmpty '\t' |> Array.map int)
|> References.show date 2
