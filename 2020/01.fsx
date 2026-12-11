#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source =
    File.linesFor date
    |> Seq.filter (System.String.IsNullOrEmpty >> not)
    |> Seq.map int

let puzzle_1 =
    let s1 = source |> Set.ofSeq
    let s2 = source |> Seq.map (fun i -> 2020 - i) |> Set.ofSeq
    Set.intersect s1 s2 |> Seq.reduce (*)

let puzzle_2 =
    source
    |> Seq.allPairs source
    |> Seq.allPairs source
    |> Seq.find (fun (a, (b, c)) -> a + b + c = 2020)
    |> fun (a, (b, c)) -> a * b * c

// 2020/01 [1]: 605364
puzzle_1 |> References.show date 1

// 2020/01 [2]: 128397680
puzzle_2 |> References.show date 2
