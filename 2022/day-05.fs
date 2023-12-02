module AdventOfCode.``2022``.``05``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 5

let test =
    @"    [D]    
[N] [C]    
[Z] [M] [P]
 1   2   3 

move 1 from 2 to 1
move 3 from 1 to 3
move 2 from 2 to 1
move 1 from 1 to 2"
        .Split '\n'

type Stack = System.Collections.Generic.Stack<char>

let to_crates num input =
    input
    |> Seq.take num
    |> Seq.transpose
    |> Seq.filter (Seq.last >> System.Char.IsNumber)
    |> Seq.map (Seq.skipWhile ((=) ' '))
    |> Seq.map (Seq.rev >>  Stack)
    |> Seq.toArray

let to_moves =
    function
    | Rx @"move (\d+) from (\d+) to (\d+)" [ n; f; t ] -> (int n), (int f), (int t)
    | x -> huh x

let run mover n input  =       
    input 
    |> Seq.skip n
    |> Seq.map to_moves
    |> Seq.fold mover (to_crates n input)
    |> Array.map (Seq.head)
    |> Text.toString

let crateMover_9000 (crates: Stack []) (n, f, t) =
    for _ in 1..n do
        let c = crates[ f - 1 ].Pop()
        crates[ t - 1 ].Push c
    crates

let crateMover_9001 (crates: Stack []) (n, f, t) =
    List.init n (fun _ -> crates[ f - 1] .Pop())
    |> List.rev
    |> List.iter (crates[ t - 1].Push)
    crates

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        source
        |> run crateMover_9000 10 
        |> should equal "CNSZFDVLJ"

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> run crateMover_9001 10 
        |> should equal "QNDWLMGNS"

