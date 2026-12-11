#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Board

let isOn = (=) '#'

let toggle board pos =
    let n = neighboors board pos |> List.map (get board)

    if get board pos |> isOn then
        let c = n |> List.filter isOn |> List.length
        if c = 2 || c = 3 then '#' else '.'
    else
        let c = n |> List.filter isOn |> List.length
        if c = 3 then '#' else '.'


let run n mapping board =
    List.fold (fun b _ -> map mapping b) board [ 1..n ]

let sum board =
    let count =
        function
        | '#' -> 1
        | _ -> 0

    rowMap board (Array.sumBy count) |> List.sum

let fix board =
    board.g[0, 0] <- '#'
    board.g[0, board.y] <- '#'
    board.g[board.x, 0] <- '#'
    board.g[board.x, board.y] <- '#'
    board

// puzzle: 1
// answer: 814
source |> init |> run 100 toggle |> sum |> References.show date 1

// puzzle: 2
// answer: 924
source
|> init
|> run 100 (fix >> toggle)
|> fix
|> sum
|> References.show date 2
