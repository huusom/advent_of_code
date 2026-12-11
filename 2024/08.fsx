#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let nodesOf (input: string seq) =
    let size = Seq.length input

    let cells =
        [ for y in 0 .. size - 1 do
            let row = Seq.item y input

            for x in 0 .. String.length row - 1 do
                let c = row[x]
                if c <> '.' then yield (c, (x, y)) ]

    cells
    |> Seq.groupBy fst
    |> Seq.map (fun (c, xs) -> c, xs |> Seq.map snd |> List.ofSeq)
    |> Map.ofSeq

let boundOf size (x, y) = x >= 0 && y >= 0 && x < size && y < size

let pairs nodes = seq {
    for a in nodes do
        for b in nodes do
            if a <> b then yield (a, b) }

let antinode ((x0, y0), (x1, y1)) =
    (2 * x1 - x0, 2 * y1 - y0)

let harmonics size ((x0, y0), (x1, y1)) =
    let dx = x1 - x0
    let dy = y1 - y0

    seq {
        yield (x1, y1)
        let mutable x, y = x1 + dx, y1 + dy

        while boundOf size (x, y) do
            yield (x, y)
            x <- x + dx
            y <- y + dy
    }

// sanity: example
let ex =
    [ "............"
      "........0..."
      ".....0......"
      ".......0...."
      "....0......."
      "......A....."
      "............"
      "............"
      "........A..."
      ".........A.."
      "............"
      "............" ]

let exNodes = nodesOf ex
let exSize = List.length ex

let ex1 =
    exNodes
    |> Map.toSeq
    |> Seq.collect (snd >> pairs >> Seq.map antinode)
    |> Seq.filter (boundOf exSize)
    |> Seq.distinct
    |> Seq.length

if ex1 <> 14 then
    failwithf "example p1 = %d" ex1

let ex2 =
    exNodes
    |> Map.toSeq
    |> Seq.collect (snd >> pairs >> Seq.collect (harmonics exSize))
    |> Seq.filter (boundOf exSize)
    |> Seq.distinct
    |> Seq.length

if ex2 <> 34 then
    failwithf "example p2 = %d" ex2

let nodes = nodesOf source
let size = Seq.length source

// 2024/08 [1]: 273
nodes
|> Map.toSeq
|> Seq.collect (snd >> pairs >> Seq.map antinode)
|> Seq.filter (boundOf size)
|> Seq.distinct
|> Seq.length
|> References.show date 1

// 2024/08 [2]
nodes
|> Map.toSeq
|> Seq.collect (snd >> pairs >> Seq.collect (harmonics size))
|> Seq.filter (boundOf size)
|> Seq.distinct
|> Seq.length
|> References.show date 2
