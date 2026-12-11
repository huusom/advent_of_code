#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.toArray

let steps input (right, down) =
    let width = input |> Seq.head |> String.length
    let length = input |> Seq.length
    seq { for i in 0 .. ((length - 1) / down) -> i * right % width, i * down }

let lookup (input: string array) (x, y) = input[y][x]

let calc input slope =
    steps input slope
    |> Seq.map (lookup input)
    |> Seq.filter ((=) '#')
    |> Seq.length

// 2020/03 [1]: 223
calc source (3, 1) |> References.show date 1

// 2020/03 [2]: 3517401300
[ 1, 1; 3, 1; 5, 1; 7, 1; 1, 2 ]
|> List.map (calc source)
|> List.map int64
|> List.fold (*) 1L
|> References.show date 2
