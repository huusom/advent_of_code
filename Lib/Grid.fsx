module Grid

#load "Pos.fsx"

/// A sparse grid: a dictionary of positions to values.
/// Cells outside the stored map read as `empty`.
/// For a fixed-size char map, see `Board`.
type 'a Grid =
    {
        cells: Map<int * int, 'a>
        empty: 'a
        width: int
        height: int
    }

let make (width: int) (height: int) (f: int -> int -> 'a) : 'a Grid =
    {
        cells =
            seq {
                for y in 0 .. height - 1 do
                    for x in 0 .. width - 1 -> ((x, y), f x y)
            }
            |> Map.ofSeq
        empty = Unchecked.defaultof<'a>
        width = width
        height = height
    }

let ofStrings (input: seq<string>) : char Grid =
    let rows = List.ofSeq input
    let height = List.length rows
    let width = rows |> List.map String.length |> List.max

    let cells =
        seq {
            for y, row in List.indexed rows do
                for x, c in row |> Seq.indexed -> ((x, y), c)
        }
        |> Map.ofSeq

    {
        cells = cells
        empty = ' '
        width = width
        height = height
    }

let inBounds (g: 'a Grid) (x, y) =
    x >= 0 && y >= 0 && x < g.width && y < g.height

let get (g: 'a Grid) p =
    match Map.tryFind p g.cells with
    | Some v -> v
    | None -> g.empty

let set (g: 'a Grid) p v = { g with cells = Map.add p v g.cells }

let findAll (g: 'a Grid) (c: 'a) =
    g.cells |> Map.toSeq |> Seq.filter (snd >> (=) c) |> Seq.map fst

let find g c = findAll g c |> Seq.head

/// The 4 edge-adjacent in-bounds neighbours of a position.
let neighbors (g: 'a Grid) (x, y) =
    Pos.dirs4 |> List.map (Pos.add (x, y)) |> List.filter (inBounds g)

/// The 8 adjacent in-bounds neighbours of a position.
let neighbors8 (g: 'a Grid) (x, y) =
    Pos.dirs8 |> List.map (Pos.add (x, y)) |> List.filter (inBounds g)

let toStrings (g: char Grid) =
    [
        for y in 0 .. g.height - 1 -> System.String(Array.ofList [ for x in 0 .. g.width - 1 -> get g (x, y) ])
    ]

let debug (g: char Grid) =
    toStrings g |> List.iter (printfn "%s")
    printfn ""
    g
