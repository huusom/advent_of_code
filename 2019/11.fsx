#load @"../references.fsx"
#load "IntCode64.fs"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

open AdventOfCode.IntCode64

type State =
    | Paint
    | Move

type Robot(initial) =
    let facing = Array.ofList Pos.dirs4
    let mutable state = Paint
    let mutable hull = initial
    let mutable index = 0
    let mutable coordinates = (0, 0)


    let paint color =
        hull <- Map.add coordinates color hull
        state <- Move

    let move direction =
        index <- index + (if direction = 0 then -1 else 1)
        if index < 0 then index <- 3
        if index > 3 then index <- 0
        coordinates <- Pos.add coordinates facing.[index]
        state <- Paint

    interface ITerm<(int * int) * int64> with
        member __.Read() =
            match Map.tryFind coordinates hull with
            | None -> 0L
            | Some c -> c

        member __.Write i =
            match state with
            | Paint -> paint i
            | Move -> move (int i)

        member __.Output = hull |> Map.toList

// 2019/11 [1]: count of panels painted at least once
let prog1 =
    { Program.Empty with
        Memory = Program.load source
        Term = Robot(Map.empty) }
    |> Program.run

prog1.Term.Output |> Seq.length |> References.show date 1

// 2019/11 [2]: the registration letters drawn on the hull
let initial = Map.add (0, 0) 1L Map.empty

let prog2 =
    { Program.Empty with
        Memory = Program.load source
        Term = Robot(initial) }
    |> Program.run

let result = prog2.Term.Output

let min_x = result |> Seq.map (fst >> fst) |> Seq.min
let max_x = result |> Seq.map (fst >> fst) |> Seq.max
let min_y = result |> Seq.map (fst >> snd) |> Seq.min
let max_y = result |> Seq.map (fst >> snd) |> Seq.max
let map = result |> Map.ofList

printfn "2019/11 [2]:"

for y in min_y .. max_y do
    for x in min_x .. max_x do
        match Map.tryFind (x, y) map with
        | Some 0L -> printf "."
        | _ -> printf "#"
    printfn ""
