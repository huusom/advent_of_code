#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.map int

// 2021/01 [1]: 1711
source
|> Seq.pairwise
|> Seq.filter (fun (a, b) -> b > a)
|> Seq.length
|> References.show date 1

// 2021/01 [2]: 1743
source
|> Seq.windowed 3
|> Seq.map Seq.sum
|> Seq.pairwise
|> Seq.filter (fun (a, b) -> b > a)
|> Seq.length
|> References.show date 2
