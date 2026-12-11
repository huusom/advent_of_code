#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date


open FSharp.Collections.ParallelSeq

let folder (a, b) l =
    match List.length l with
    | l' when l' < a -> l', 1
    | l' when l' = a -> a, (b + 1)
    | _ -> a, b

let containers = source |> Seq.map int |> Seq.toList |> Arith.subsets

// puzzle: 1
// answer: 1638
containers
|> PSeq.filter (List.sum >> (=) 150)
|> PSeq.length
|> References.show date 1

// puzzle: 2
// answer: 17
containers
|> PSeq.filter (List.sum >> (=) 150)
|> PSeq.fold folder (150, 0)
|> snd
|> References.show date 2
