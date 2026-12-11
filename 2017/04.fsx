#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let input = File.linesFor date

let parse input =
    let a = input |> split ' '
    let s = Set.ofArray a

    if a.Length = s.Count then Some s else None

let valid (s: Set<string>) =
    let n = Set.map (Seq.sort >> toString) s
    Set.count s = Set.count n

// 2017/04 [1]: 466
input |> Seq.choose parse |> Seq.length |> References.show date 1

// 2017/04 [2]: 251
input |> Seq.choose parse |> Seq.filter valid |> Seq.length |> References.show date 2
