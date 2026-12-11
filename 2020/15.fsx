#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let source = "12,20,0,6,1,17,7"

type Game =
    { turn: int
      spoken: int
      history: Map<int, int * int> }

let parse input =
    let data = input |> split ','

    { turn = data.Length
      spoken = data |> Array.last |> int
      history =
          data
          |> Seq.mapi (fun i s -> int s, (i + 1, 0))
          |> Map.ofSeq }

let speek game =
    match Map.tryFind game.spoken game.history with
    | None -> 0
    | Some(_, 0) -> 0
    | Some(t1, t0) -> t1 - t0

let insert game num =
    let t = game.turn + 1

    match Map.tryFind num game.history with
    | None ->
        { spoken = num
          turn = t
          history = Map.add num (t, 0) game.history }
    | Some(t0, _) ->
        { spoken = num
          turn = t
          history = Map.add num (t, t0) game.history }

let rec run steps game =
    if steps <= game.turn then
        game.spoken
    else
        game |> speek |> insert game |> run steps

// sanity: known sample answers
if not (parse "1,3,2" |> run 2020 = 1) then failwith "sample 1,3,2 failed"
if not (parse "2,1,3" |> run 2020 = 10) then failwith "sample 2,1,3 failed"

// 2020/15 [1]: 866
source |> parse |> run 2020 |> References.show date 1

// 2020/15 [2]: 1437692
source |> parse |> run 30000000 |> References.show date 2
