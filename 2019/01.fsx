#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let first i = i / 3 - 2

let rec second i =
    let chooser x = if x <= 0 then None else Some(x, x)

    Seq.unfold (first >> chooser) i |> Seq.sum

// sanity checks from the puzzle statement
for a, b in [ 1969, 654; 100756, 33583 ] do
    if first a <> b then failwithf "first %i <> %i" (first a) b

for a, b in [ 14, 2; 1969, 966; 100756, 50346 ] do
    if second a <> b then failwithf "second %i <> %i" (second a) b

let modules = source |> Seq.map int |> Seq.cache

// 2019/01 [1]: 3311492
modules |> Seq.sumBy first |> References.show date 1

// 2019/01 [2]: 4964376
modules |> Seq.sumBy second |> References.show date 2
