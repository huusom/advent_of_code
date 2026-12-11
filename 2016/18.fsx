#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let is_trap =
    function
    | "^^."
    | ".^^"
    | "^.."
    | "..^" -> '^'
    | _ -> '.'

let next row =
    sprintf ".%s." row
    |> Seq.windowed 3
    |> Seq.map (fun w -> is_trap (System.String(w)))
    |> System.String.Concat

let counter = Seq.sumBy (function
    | '.' -> 1
    | _ -> 0)

let rec count row total =
    function
    | 0 -> total
    | i -> count (next row) (total + counter row) (i - 1)

// 2016/18 [1]: 2016
count source 0 40 |> References.show date 1

// 2016/18 [2]: 19998750
count source 0 400000 |> References.show date 2
