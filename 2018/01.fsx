#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let data = source |> Seq.map int |> Array.ofSeq

// 2018/01 [1]: 553
data |> Array.sum |> References.show date 1

// 2018/01 [2]: 78724
let mutable i = 0
let mutable freq = 0
let history = System.Collections.Generic.HashSet<int>()

while history.Add freq do
    freq <- freq + data[i % data.Length]
    i <- i + 1

freq |> References.show date 2
