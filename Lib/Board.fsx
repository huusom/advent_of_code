module Board

#load "Pos.fsx"

/// A fixed-size rectangular char grid.
/// For a sparse, generic grid, see `Grid`.
type Board = { g: char[,]; width: int; height: int }

let ofStrings (input: seq<string>) : Board =
    let g = array2D input

    {
        g = g
        width = Array2D.length2 g
        height = Array2D.length1 g
    }

let get (b: Board) (x, y) = b.g[y, x]

let inBounds (b: Board) (x, y) =
    x >= 0 && y >= 0 && x < b.width && y < b.height

let map (mapping: Board -> int * int -> char) (b: Board) : Board =
    {
        g = Array2D.init b.height b.width (fun y x -> mapping b (x, y))
        width = b.width
        height = b.height
    }

/// The 4 edge-adjacent in-bounds neighbours of a position.
let neighbors (b: Board) (x, y) =
    Pos.dirs4 |> List.map (Pos.add (x, y)) |> List.filter (inBounds b)

/// The 8 adjacent in-bounds neighbours of a position.
let neighbors8 (b: Board) (x, y) =
    Pos.dirs8 |> List.map (Pos.add (x, y)) |> List.filter (inBounds b)

let findAll (b: Board) (c: char) =
    seq {
        for y in 0 .. b.height - 1 do
            for x in 0 .. b.width - 1 -> (x, y)
    }
    |> Seq.filter (get b >> (=) c)

let find b c = findAll b c |> Seq.head

let toStrings (b: Board) =
    [ for y in 0 .. b.height - 1 -> System.String(b.g[y, *]) ]

let debug (b: Board) =
    toStrings b |> List.iter (printfn "%s")
    printfn ""
    b
