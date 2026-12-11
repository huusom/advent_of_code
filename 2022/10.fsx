#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

type State = System.Collections.Generic.Dictionary<int, int>

let state = State()

let cycle (x, c) =
    state.Add(c + 1, x)
    (x, c + 1)

let update x' (x, c) = (x + x', c)

let parse state =
    function
    | Rx @"^addx (-?\d+)" [ x ] -> state |> cycle |> cycle |> update (int x)
    | _ -> state |> cycle

let run input =
    state.Clear()
    input |> Seq.fold parse (1, 0) |> ignore
    state

let count (state: State) =
    [ for c in 20 .. 40 .. 220 -> state.[c] * c ] |> List.sum

let render (state: State) =
    [ for y in 0 .. 5 ->
        [ for x in (y * 40 + 1) .. (y * 40 + 40) -> state.[x] ]
        |> List.mapi (fun i x -> if abs (x - i) <= 1 then '#' else '.')
        |> toString ]

// sanity: large example draws letters and has total signal 13140
let large =
    """addx 15
addx -11
addx 6
addx -3
addx 5
addx -1
addx -8
addx 13
addx 4
noop
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx -35
addx 1
addx 24
addx -19
addx 1
addx 16
addx -11
noop
noop
addx 21
addx -15
noop
noop
addx -3
addx 9
addx 1
addx -3
addx 8
addx 1
addx 5
noop
noop
noop
noop
noop
addx -36
noop
addx 1
addx 7
noop
noop
noop
addx 2
addx 6
noop
noop
noop
noop
noop
addx 1
noop
noop
addx 7
addx 1
noop
addx -13
addx 13
addx 7
noop
addx 1
addx -33
noop
noop
noop
addx 2
noop
noop
noop
addx 8
noop
addx -1
addx 2
addx 1
noop
addx 17
addx -9
addx 1
addx 1
addx -3
addx 11
noop
noop
addx 1
noop
addx 1
noop
noop
addx -13
addx -19
addx 1
addx 3
addx 26
addx -30
addx 12
addx -1
addx 3
addx 1
noop
noop
noop
addx -9
addx 18
addx 1
addx 2
noop
noop
addx 9
noop
noop
noop
addx -1
addx 2
addx -37
addx 1
addx 3
noop
addx 15
addx -21
addx 22
addx -6
addx 1
noop
addx 2
addx 1
noop
addx -10
noop
noop
addx 20
addx 1
addx 2
addx 2
addx -6
addx -11
noop
noop
noop""".Split('\n')

if count (run large) <> 13140 then
    failwith "example p1 wrong"

// 2022/10 [1]: 14060
count (run source) |> References.show date 1

// 2022/10 [2]: see rendered CRT below
let crt = render (run source)
crt |> List.iter (fun s -> printfn "%s" s)
crt |> References.show date 2
