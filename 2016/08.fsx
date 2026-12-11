#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let show g =
    let h = Array2D.length1 g

    [ for y in 0 .. (h - 1) -> toString g[y, *] ]
    |> String.concat System.Environment.NewLine

let step g l =
    let h = Array2D.length1 g
    let w = Array2D.length2 g

    match l with
    | Rx "rect (\d+)x(\d+)" [ a; b ] ->
        for y in 0 .. ((int b) - 1) do
            for x in 0 .. ((int a) - 1) do
                Array2D.set g y x '#'

    | Rx "rotate column x=(\d+) by (\d+)" [ a; b ] ->
        let x = int a
        let p = int b
        let t = g[*, x]

        for y in 0 .. (h - 1) do
            g[(y + p) % h, x] <- t[y]

    | Rx "rotate row y=(\d+) by (\d+)" [ a; b ] ->
        let y = int a
        let p = int b
        let t = g[y, *]

        for x in 0 .. (w - 1) do
            g[y, (x + p) % w] <- t[x]

    | _ -> References.unreachable l

    g

let screen = source |> Seq.fold step (Array2D.create 6 50 '.') |> show

// 2016/08 [1]: 128
screen
|> Seq.sumBy (function
    | '#' -> 1
    | _ -> 0)
|> References.show date 1

// 2016/08 [2]: the letters on the lit screen
printfn "%s" screen
References.show date 2 ()
