#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

type G = { g: char[,]; h: int; w: int }

let ofGrid (input: string seq) =
    let a = array2D input
    { g = a; h = Array2D.length1 a; w = Array2D.length2 a }

let get (G: G) (x, y) =
    if x < 0 || y < 0 || x >= G.w || y >= G.h then ' ' else G.g[y, x]

let regionFrom G (start: int * int) plant =
    let mutable seen = Set.empty
    let stack = System.Collections.Generic.Stack<int * int>()
    stack.Push start

    while stack.Count > 0 do
        let (x, y) as loc = stack.Pop()

        if not (Set.contains loc seen) && get G loc = plant then
            seen <- Set.add loc seen
            stack.Push(x - 1, y)
            stack.Push(x + 1, y)
            stack.Push(x, y - 1)
            stack.Push(x, y + 1)

    seen

let regions G =
    let mutable seen = Set.empty

    [ for y in 0 .. G.h - 1 do
        for x in 0 .. G.w - 1 do
            let plant = get G (x, y)

            if not (Set.contains (x, y) seen) && plant <> ' ' then
                let r = regionFrom G (x, y) plant
                seen <- Set.union seen r
                yield (plant, r) ]

let perimeter G plant plots =
    plots
    |> Seq.sumBy (fun (x, y) ->
        [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]
        |> List.sumBy (fun p -> if get G p = plant then 0 else 1))

let sides G plant plots =
    // count polygon corners at every grid vertex touching the region
    let cornerCount nw ne sw se =
        let inr p = Set.contains p plots
        let k = [ nw; ne; sw; se ] |> List.sumBy (fun p -> if inr p then 1 else 0)

        if k = 4 || k = 0 then
            0
        elif k = 2 then
            // diagonal pinch counts as two corners; adjacent pair is straight
            if (inr nw && inr se) || (inr ne && inr sw) then
                2
            else
                0
        else
            1

    let vertices =
        seq {
            for (x, y) in plots do
                yield (x, y)
                yield (x + 1, y)
                yield (x, y + 1)
                yield (x + 1, y + 1)
        }
        |> Set.ofSeq

    vertices
    |> Set.toSeq
    |> Seq.sumBy (fun (px, py) -> cornerCount (px - 1, py - 1) (px, py - 1) (px - 1, py) (px, py))

let price1 G (plant, plots) =
    Seq.length plots * perimeter G plant plots

let price2 G (plant, plots) = Seq.length plots * sides G plant plots

// sanity: examples
let exA =
    ofGrid [ "AAAA"; "BBCD"; "BBCC"; "EEEC" ]

if exA |> regions |> Seq.sumBy (price1 exA) <> 140 then
    failwith "example A p1"

if exA |> regions |> Seq.sumBy (price2 exA) <> 80 then
    failwith "example A p2"

let exB = ofGrid [ "OOOOO"; "OXOXO"; "OOOOO"; "OXOXO"; "OOOOO" ]

if exB |> regions |> Seq.sumBy (price1 exB) <> 772 then
    failwith "example B p1"

if exB |> regions |> Seq.sumBy (price2 exB) <> 436 then
    failwith "example B p2"

let exC =
    ofGrid [ "EEEEE"; "EXXXX"; "EEEEE"; "EXXXX"; "EEEEE" ]

if exC |> regions |> Seq.sumBy (price2 exC) <> 236 then
    failwith "example C p2"

let exD =
    ofGrid [ "AAAAAA"; "AAABBA"; "AAABBA"; "ABBAAA"; "ABBAAA"; "AAAAAA" ]

if exD |> regions |> Seq.sumBy (price2 exD) <> 368 then
    failwith "example D p2"

let big =
    ofGrid
        [ "RRRRIICCFF"
          "RRRRIICCCF"
          "VVRRRCCFFF"
          "VVRCCCJFFF"
          "VVVVCJJCFE"
          "VVIVCCJJEE"
          "VVIIICJJEE"
          "MIIIIIJJEE"
          "MIIISIJEEE"
          "MMMISSJEEE" ]

if big |> regions |> Seq.sumBy (price1 big) <> 1930 then
    failwith "example big p1"

let G = ofGrid source

// 2024/12 [1]: 1352976
regions G |> Seq.sumBy (price1 G) |> References.show date 1

// 2024/12 [2]
regions G |> Seq.sumBy (price2 G) |> References.show date 2
