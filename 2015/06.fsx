#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date 

open Regex

type Instruction =
    | Off
    | On
    | Toggle

let parse =
    function
    | Rx @"turn off (\d+),(\d+) through (\d+),(\d+)" [ a; b; c; d ] -> (int a, int b, int c, int d, Off)
    | Rx @"turn on (\d+),(\d+) through (\d+),(\d+)" [ a; b; c; d ] -> (int a, int b, int c, int d, On)
    | Rx @"toggle (\d+),(\d+) through (\d+),(\d+)" [ a; b; c; d ] -> (int a, int b, int c, int d, Toggle)
    | x -> failwithf "%A" x


let count (array: int[,]) =
    seq {
        for w in 0 .. (array.GetLength(0) - 1) do
            array.[w, *] |> Seq.sum
    }
    |> Seq.sum

let scanner_1 array (x, y, w, h, i) =
    for x' in x..w do
        for y' in y..h do
            let c = Array2D.get array x' y'

            match i with
            | Off -> array.[x', y'] <- 0
            | On -> array.[x', y'] <- 1
            | Toggle -> array.[x', y'] <- if (c = 0) then 1 else 0

    array


let scanner_2 array (x, y, w, h, i) =
    for x' in x..w do
        for y' in y..h do
            let c = Array2D.get array x' y'

            match i with
            | Off -> array.[x', y'] <- max 0 (c - 1)
            | On -> array.[x', y'] <- c + 1
            | Toggle -> array.[x', y'] <- c + 2

    array


// puzzle: 1
// answer: 569999
source
|> Seq.map parse
|> Seq.fold scanner_1 (Array2D.create 1000 1000 0)
|> count
|> References.show date 1


// puzzle: 2
// answer: 17836115
source
|> Seq.map parse
|> Seq.fold scanner_2 (Array2D.create 1000 1000 0)
|> count
|> References.show date 2

