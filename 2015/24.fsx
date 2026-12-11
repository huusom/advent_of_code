#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.map (int64) |> List.ofSeq

let entanglement groups inputs =
    let weight = (Seq.sum inputs) / (int64 groups)
    let max = (Seq.length inputs) / groups - 1

    seq { 2..max }
    |> Seq.map (fun n -> Arith.choose n inputs)
    |> Seq.concat
    |> Seq.filter (List.sum >> (=) weight) //(fun l -> weight = (List.sum l))
    |> Seq.groupBy (List.length)
    |> Seq.minBy fst
    |> snd
    |> Seq.map (Seq.reduce (*))
    |> Seq.min

// puzzle: 1
// answer: 10723906903L
source |> entanglement 3 |> References.show date 1


// puzzle: 2
// answer: 74850409L
source |> entanglement 4 |> References.show date 2
