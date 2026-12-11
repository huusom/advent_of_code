#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let grid = array2D source
let h = Array2D.length1 grid
let w = Array2D.length2 grid

let get (x, y) =
    if x < 0 || y < 0 || x >= w || y >= h then ' ' else grid[y, x]

// part 1: count XMAS in 8 directions from each start cell
let dirs = Pos.dirs8

let count1 () =
    [ for y in 0 .. h - 1 do
        for x in 0 .. w - 1 do
            for (dx, dy) in dirs do
                if
                    List.indexed [ 'X'; 'M'; 'A'; 'S' ]
                    |> List.forall (fun (i, c) -> get(x + dx * i, y + dy * i) = c)
                then
                    yield 1 ]
    |> List.sum

let count2 () =
    [ for y in 0 .. h - 1 do
        for x in 0 .. w - 1 do
            if grid[y, x] = 'A' then
                let tl, tr = get(x - 1, y - 1), get(x + 1, y - 1)
                let bl, br = get(x - 1, y + 1), get(x + 1, y + 1)

                let diag1 = (tl = 'M' && br = 'S') || (tl = 'S' && br = 'M')

                let diag2 = (tr = 'M' && bl = 'S') || (tr = 'S' && bl = 'M')

                if diag1 && diag2 then
                    yield 1 ]
    |> List.sum

// sanity: example
let ex =
    [ "MMMSXXMASM"; "MSAMXMSMSA"; "AMXSXMAAMM"; "MSAMASMSMX"; "XMASAMXAMM"
      "XXAMMXXAMA"; "SMSMSASXSS"; "SAXAMASAAA"; "MAMMMXMMMM"; "MXMXAXMASX" ]

let run1 (g: char[,]) =
    let hh = Array2D.length1 g
    let ww = Array2D.length2 g

    let gget (x, y) =
        if x < 0 || y < 0 || x >= ww || y >= hh then ' ' else g[y, x]

    [ for y in 0 .. hh - 1 do
        for x in 0 .. ww - 1 do
            for (dx, dy) in dirs do
                if
                    List.indexed [ 'X'; 'M'; 'A'; 'S' ]
                    |> List.forall (fun (i, c) -> gget(x + dx * i, y + dy * i) = c)
                then
                    yield 1 ]
    |> List.sum

let run2 (g: char[,]) =
    let hh = Array2D.length1 g
    let ww = Array2D.length2 g

    let gget (x, y) =
        if x < 0 || y < 0 || x >= ww || y >= hh then ' ' else g[y, x]

    [ for y in 0 .. hh - 1 do
        for x in 0 .. ww - 1 do
            if g[y, x] = 'A' then
                let tl, tr = gget(x - 1, y - 1), gget(x + 1, y - 1)
                let bl, br = gget(x - 1, y + 1), gget(x + 1, y + 1)

                if
                    ((tl = 'M' && br = 'S') || (tl = 'S' && br = 'M'))
                    && ((tr = 'M' && bl = 'S') || (tr = 'S' && bl = 'M'))
                then
                    yield 1 ]
    |> List.sum

let exG = array2D ex

if run1 exG <> 18 then
    failwithf "example p1 = %d" (run1 exG)

if run2 exG <> 9 then
    failwithf "example p2 = %d" (run2 exG)

// 2024/04 [1]: 2639
count1 () |> References.show date 1

// 2024/04 [2]: 2005
count2 () |> References.show date 2
