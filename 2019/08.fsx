#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let w = 25
let h = 6
let source = File.textFor date |> Seq.chunkBySize (w * h)

let count ch = Seq.sumBy (function
    | x when x = ch -> 1
    | _ -> 0)

let colors =
    seq {
        for i in 0 .. (w * h - 1) do
            source |> Seq.map (Seq.item i) |> Seq.find ((<>) '2')
    }

// 2019/08 [1]: 2159
source
|> Seq.minBy (count '0')
|> fun l -> (count '2' l) * (count '1' l)
|> References.show date 1

// 2019/08 [2]: the registration letters
colors
|> Seq.map (function
    | '0' -> ' '
    | _ -> 'X')
|> Seq.splitInto 6
|> Seq.map (fun x -> System.String(x))
|> Seq.toList
|> References.show date 2
