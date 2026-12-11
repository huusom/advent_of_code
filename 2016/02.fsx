#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let pad1 = [ "123"; "456"; "789" ] |> array2D

let pad2 = [ "  1  "; " 234 "; "56789"; " ABC "; "  D  " ] |> array2D

let password pad input =
    let w = Array2D.length1 pad
    let h = Array2D.length2 pad
    let get (x, y) = pad.[y, x]

    let i =
        seq {
            for x in 0 .. (w - 1) do
                for y in 0 .. (h - 1) do
                    if get (x, y) = '5' then
                        yield (x, y)
        }
        |> Seq.head

    let canMove (x, y) =
        x >= 0 && x < w && y >= 0 && y < h && (get (x, y) <> ' ')

    let move (x, y) d =
        match d with
        | 'U' -> (x, y - 1)
        | 'L' -> (x - 1, y)
        | 'R' -> (x + 1, y)
        | _ -> (x, y + 1)
        |> fun p -> if canMove p then p else (x, y)

    input
    |> Seq.scan (Seq.fold move) i
    |> Seq.tail
    |> Seq.map get
    |> Seq.toArray
    |> System.String

// 2016/02 [1]: "19636"
password pad1 source |> References.show date 1

// 2016/02 [2]: "3CC43"
password pad2 source |> References.show date 2
