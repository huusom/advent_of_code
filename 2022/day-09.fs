module AdventOfCode.``2022``.``09``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 9

let test =
    @"R 4
U 4
L 3
D 1
R 4
D 1
L 5
R 2"
    |> Text.splitOn nl

type Knot = int * int

type Bridge = { Knots: Knot list; Pos: Knot Set }

let init length =
    { Knots = List.replicate length (0, 0)
      Pos = Set.ofList [ 0, 0 ] }

let add a b = (fst a + fst b), (snd a + snd b)
let sub a b = (fst a - fst b), (snd a - snd b)

let manhattan a b =
    abs (fst a - fst b) + abs (snd a - snd b)

let adjust knots t =
    let h = List.head knots
    let m = manhattan t h
    let x, y = sub h t


    let t' =
        if m > 1 then
            add t (sign x, sign y)
        else
            t

    let t' = if t' = h then t else t'
    t' :: knots

let move bridge delta =
    let knots =
        List.fold adjust [ add delta bridge.Knots.Head ] bridge.Knots.Tail
        |> List.rev

    { Knots = knots
      Pos = Set.add (List.last knots) bridge.Pos }

let parse bridge input =
    match input with
    | Rx "R (\d+)" [ r ] -> List.replicate (int r) (1, 0)
    | Rx "L (\d+)" [ l ] -> List.replicate (int l) (-1, 0)
    | Rx "D (\d+)" [ d ] -> List.replicate (int d) (0, -1)
    | Rx "U (\d+)" [ u ] -> List.replicate (int u) (0, 1)
    | x -> huh x
    |> List.fold move bridge

let eval length input = 
    let b = input |> Seq.fold parse (init length)
    b.Pos.Count

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> eval 2 
        |> should equal 6486

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        source
        |> eval 10 
        |> should equal 2678

