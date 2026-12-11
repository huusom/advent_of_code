#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let adder state =
    function
    | "" -> 0 :: state
    | n -> (int n + state.Head) :: state.Tail

let totals = source |> Seq.fold adder [ 0 ]

// 2022/01 [1]: 71502
List.max totals |> References.show date 1

// 2022/01 [2]: 208191
totals |> List.sortDescending |> List.take 3 |> List.sum |> References.show date 2
