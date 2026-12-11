#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let correct f input =
    input
    |> Seq.transpose
    |> Seq.map (Seq.countBy id >> f snd >> fst)
    |> toString

// 2016/06 [1]: xhnqpqql
source |> correct Seq.maxBy |> References.show date 1

// 2016/06 [2]: brhailro
source |> correct Seq.minBy |> References.show date 2
