#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

type Knot = int * int

type Bridge =
    { Knots: Knot list
      Pos: Set<Knot> }

let init length =
    { Knots = List.replicate length (0, 0)
      Pos = Set.ofList [ (0, 0) ] }

let adjust (knots: Knot list) t =
    let h = List.head knots
    let x, y = Pos.sub h t

    let t' =
        if abs x > 1 || abs y > 1 then
            Pos.add t (Pos.direction (0, 0) (x, y))
        else
            t

    t' :: knots

let move bridge delta =
    let knots =
        List.fold adjust [ Pos.add delta bridge.Knots.Head ] bridge.Knots.Tail
        |> List.rev

    { Knots = knots
      Pos = Set.add (List.last knots) bridge.Pos }

let parse bridge input =
    (match input with
     | Rx "R (\d+)" [ r ] -> List.replicate (int r) (1, 0)
     | Rx "L (\d+)" [ l ] -> List.replicate (int l) (-1, 0)
     | Rx "D (\d+)" [ d ] -> List.replicate (int d) (0, -1)
     | Rx "U (\d+)" [ u ] -> List.replicate (int u) (0, 1)
     | x -> References.unreachable x)
    |> List.fold move bridge

let eval length input =
    let b = input |> Seq.fold parse (init length)
    b.Pos.Count

// sanity: example
let ex =
    [ "R 4"; "U 4"; "L 3"; "D 1"; "R 4"; "D 1"; "L 5"; "R 2" ]

if eval 2 ex <> 13 then
    failwith "example p1 wrong"

let ex2 =
    [ "R 5"; "U 8"; "L 8"; "D 3"; "R 17"; "D 10"; "L 25"; "U 20" ]

if eval 10 ex2 <> 36 then
    failwith "example p2 wrong"

// 2022/09 [1]: 6486
eval 2 source |> References.show date 1

// 2022/09 [2]: 2678
eval 10 source |> References.show date 2
