#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let tokenize (line: string) =
    line.Split([| " -> "; "," |], System.StringSplitOptions.RemoveEmptyEntries)
    |> Seq.map int
    |> Seq.chunkBySize 2
    |> Seq.map (function
        | [| a; b |] -> (a, b)
        | x -> References.unreachable x)

let explode ((x1, y1), (x2, y2)) =
    let dx = sign (x2 - x1)
    let dy = sign (y2 - y1)

    if dx = 0 then
        [ for y in y1 .. dy .. y2 -> (x1, y) ]
    else
        [ for x in x1 .. dx .. x2 -> (x, y1) ]

let create (input: seq<string>) =
    let grid = System.Collections.Generic.Dictionary<int * int, char>()

    input
    |> Seq.map tokenize
    |> Seq.map Seq.pairwise
    |> Seq.concat
    |> Seq.collect explode
    |> Seq.iter (fun k -> grid[k] <- '#')

    grid

let rec dropper coord goal filter (grid: System.Collections.Generic.Dictionary<int * int, char>) =
    match coord with
    | k when goal grid k -> None
    | (x, y) ->
        [ (x, y + 1); (x - 1, y + 1); (x + 1, y + 1) ]
        |> List.filter (filter grid)
        |> (function
            | [] ->
                grid[coord] <- 'O'
                Some(1, grid)
            | h :: _ -> dropper h goal filter grid)

let run goal filter (grid: System.Collections.Generic.Dictionary<int * int, char>) =
    Seq.unfold (dropper (500, 0) goal filter) grid |> Seq.sum

// sanity: example
let ex = [ "498,4 -> 498,6 -> 496,6"; "503,4 -> 502,4 -> 502,9 -> 494,9" ]

let abyssOf (grid: System.Collections.Generic.Dictionary<int * int, char>) =
    grid.Keys |> Seq.maxBy snd |> snd

let exGrid = create ex
let exAbyss = abyssOf exGrid + 2

if
    run (fun (_: System.Collections.Generic.Dictionary<int * int, char>) (_, y) -> y >= exAbyss)
        (fun (g: System.Collections.Generic.Dictionary<int * int, char>) k ->
            not (g.ContainsKey k))
        (create ex)
    <> 24
then
    failwith "example p1 wrong"

let exGrid2 = create ex

if
    run
        (fun (g: System.Collections.Generic.Dictionary<int * int, char>) k -> g.ContainsKey k)
        (fun (g: System.Collections.Generic.Dictionary<int * int, char>) (_, y as k) ->
            y < exAbyss && not (g.ContainsKey k))
        exGrid2
    <> 93
then
    failwith "example p2 wrong"

let grid1 = create source
let abyss1 = abyssOf grid1 + 2

// 2022/14 [1]: 779
run
    (fun (_: System.Collections.Generic.Dictionary<int * int, char>) (_, y) -> y >= abyss1)
    (fun (g: System.Collections.Generic.Dictionary<int * int, char>) k -> not (g.ContainsKey k))
    grid1
|> References.show date 1

let grid2 = create source
let abyss2 = abyssOf grid2 + 2

// 2022/14 [2]: 27426
run
    (fun (g: System.Collections.Generic.Dictionary<int * int, char>) k -> g.ContainsKey k)
    (fun (g: System.Collections.Generic.Dictionary<int * int, char>) (_, y as k) ->
        y < abyss2 && not (g.ContainsKey k))
    grid2
|> References.show date 2
