#load @"../references.fsx"

let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let source = File.textFor date 

let move (x, y) =
    function
    | '^' -> (x, y + 1)
    | '>' -> (x + 1, y)
    | '<' -> (x - 1, y)
    | 'v' -> (x, y - 1)
    | _ -> failwith "Huh?"


let calc input = input |> Seq.scan move (0, 0)

let evenodd i x = (i % 2 = 0), x

let filter f input =
    input
    |> Seq.mapi evenodd
    |> Seq.filter (fun (santa, _) -> santa = f)
    |> Seq.map snd


// puzzle: 1
// answer: 2081
source |> calc |> Seq.distinct |> Seq.length |> References.show date 1 

// puzzle: 2
// answer: 2341
let santas = source |> filter true |> calc
let robots = source |> filter false |> calc

Seq.append santas robots |> Seq.distinct |> Seq.length |> References.show date 2
