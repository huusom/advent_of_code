#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let findNumbers input =
    let rx = System.Text.RegularExpressions.Regex @"\d+"

    input
    |> Seq.mapi (fun i l -> rx.Matches l |> Seq.map (fun m -> m.Index, i, m.Value))
    |> Seq.concat

let neighboors matrix (x, y, number: string) =
    let y_min = max 0 (y - 1)
    let y_max = min (Array2D.length2 matrix) (y + 1)
    let x_min = max 0 (x - 1)
    let x_max = min (Array2D.length1 matrix) (x + number.Length)
    matrix[y_min .. y_max, x_min .. x_max]

let isValid (slice: char[,]) =
    [ for i in 0 .. Array2D.length1 slice - 1 do
        for j in 0 .. Array2D.length2 slice - 1 -> slice.[i, j] ]
    |> Seq.forall (function
        | '.' -> true
        | c when System.Char.IsDigit c -> true
        | _ -> false)
    |> not

let chooseGear m (x, y, number: string) =
    let n = int number
    let y_min = max 0 (y - 1)
    let x_min = max 0 (x - 1)
    let y_max = min (Array2D.length2 m - 1) (y + 1)
    let x_max = min (Array2D.length1 m - 1) (x + number.Length)

    seq {
        for y' in y_min .. y_max do
            for x' in x_min .. x_max do
                if m[y', x'] = '*' then
                    yield (x', y')
    }
    |> Seq.map (fun c -> c, n)

let eval input =
    let m = array2D input

    let p1 =
        input
        |> findNumbers
        |> Seq.filter (neighboors m >> isValid)
        |> Seq.map (fun (_, _, n) -> int n)
        |> Seq.sum

    let p2 =
        input
        |> findNumbers
        |> Seq.collect (chooseGear m)
        |> Seq.groupBy fst
        |> Seq.filter (snd >> Seq.length >> (=) 2)
        |> Seq.map snd
        |> Seq.map (Seq.map snd >> Seq.reduce (*))
        |> Seq.sum

    p1, p2

// sanity: example
let ex =
    [ "467..114.."
      "...*......"
      "..35..633."
      "......#..."
      "617*......"
      ".....+.58."
      "..592....."
      "......755."
      "...$.*...."
      ".664.598.." ]

if eval ex <> (4361, 467835) then
    failwithf "example wrong: %A" (eval ex)

let (p1, p2) = eval (List.ofSeq source)
p1 |> References.show date 1 // 2023/03 [1]: 522726
p2 |> References.show date 2 // 2023/03 [2]: 81721933
