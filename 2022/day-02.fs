module AdventOfCode.``2022``.``02``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 2

let test =
    @"A Y
B X
C Z"
    |> split nl

type Game =
    | Rock
    | Paper
    | Scissors

let parse input =
    let map =
        function
        | "A"
        | "X" -> Rock
        | "B"
        | "Y" -> Paper
        | _ -> Scissors

    match input with
    | Rx "(\w) (\w)" [ i; j ] -> (map i), (map j)
    | x -> huh x

let value =
    function
    | Rock -> 1
    | Paper -> 2
    | Scissors -> 3

let score game =
    match game with
    | Rock, Paper -> 6
    | Rock, Scissors -> 0
    | Paper, Rock -> 0
    | Paper, Scissors -> 6
    | Scissors, Rock -> 6
    | Scissors, Paper -> 0
    | _ -> 3
    |> (+) (value (snd game))

let errata game = 
    match game  with 
    | other, Paper -> other, other
    | Rock, Rock -> Rock, Scissors
    | Paper, Rock -> Paper, Rock
    | Scissors, Rock -> Scissors, Paper
    | Rock, Scissors -> Rock, Paper
    | Paper, Scissors -> Paper, Scissors
    | Scissors, Scissors -> Scissors, Rock

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.map parse
        |> Seq.sumBy score
        |> should equal 13009


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        source
        |> Seq.map (parse >> errata)
        |> Seq.sumBy score
        |> should equal 10398
 