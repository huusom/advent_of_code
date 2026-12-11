#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let dirs = [| 0, -1; 1, 0; 0, 1; -1, 0 |] // ^ v... order: use index 0..3 = ^ > v <

let turnRight d = (d + 1) % 4

// simulate: grid as char[,], start (x,y), blocked extra obstacle (ex,ey) option
// returns None if loop detected, else Some set of visited positions
let simulate (g: char[,]) (start: int * int) (extra: option<int * int>) =
    let h = Array2D.length1 g
    let w = Array2D.length2 g

    let isObs x y =
        (x >= 0 && y >= 0 && x < w && y < h && g[y, x] = '#')
        || (match extra with
            | Some(ex, ey) -> x = ex && y = ey
            | None -> false)

    let mutable d = 0 // facing up
    let mutable pos = start
    let mutable visited = Set.empty
    let mutable seenState = Set.empty
    let mutable loop = false

    while not loop && (fst pos >= 0 && snd pos >= 0 && fst pos < w && snd pos < h) do
        visited <- visited.Add pos

        if seenState.Contains(pos, d) then
            loop <- true
        else
            seenState <- seenState.Add(pos, d)

        if not loop then
            let (dx, dy) = dirs[d]
            let nx, ny = fst pos + dx, snd pos + dy

            if nx < 0 || ny < 0 || nx >= w || ny >= h then
                pos <- (nx, ny) // leaves the grid; loop condition ends it
            elif isObs nx ny then
                d <- turnRight d
            else
                pos <- (nx, ny)

    if loop then
        None
    else
        Some visited

let findStart (g: char[,]) =
    let h = Array2D.length1 g
    let w = Array2D.length2 g

    [ for y in 0 .. h - 1 do
        for x in 0 .. w - 1 do
            if g[y, x] = '^' then yield (x, y) ]
    |> List.head

// sanity: example
let exG =
    array2D
        [ "....#....."
          ".........#"
          ".........."
          "..#......."
          ".......#.."
          ".........."
          ".#..^....."
          "........#."
          "#........."
          "......#..." ]

let exStart = findStart exG
let exVisited = simulate exG exStart None

if Option.get exVisited |> Set.count <> 41 then
    failwithf "example p1 = %d" (Option.get exVisited |> Set.count)

let exPath = Option.get exVisited

let exLoops =
    exPath
    |> Set.filter (fun p -> p <> exStart)
    |> Seq.filter (fun p -> simulate exG exStart (Some p) |> Option.isNone)
    |> Seq.length

if exLoops <> 6 then
    failwithf "example p2 = %d" exLoops

let g = array2D source
let start = findStart g

// 2024/06 [1]: 5409
simulate g start None |> Option.get |> Set.count |> References.show date 1

let path = simulate g start None |> Option.get

// 2024/06 [2]
path
|> Set.filter (fun p -> p <> start)
|> Seq.filter (fun p -> simulate g start (Some p) |> Option.isNone)
|> Seq.length
|> References.show date 2
