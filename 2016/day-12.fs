module AdventOfCode.``2016``.``12``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 12

let program = source |> Array.ofSeq

let index =
    function
    | "a" -> 0
    | "b" -> 1
    | "c" -> 2
    | "d" -> 3
    | "p" -> 4
    | x -> huh x

let rec eval memory =
    let peek reg = Array.get memory (index reg)
    let poke reg = Array.set memory (index reg)
    let add reg v = (peek reg) + v |> poke reg

    let p = peek "p"

    if p >= program.Length then
        memory
    else
        // printfn "%A: %s" memory program[p]
        match program[p] with
        | Rx @"cpy (-?\d+) ([a-d])" [ v; r ] ->
            poke r (int v)
            add "p" 1
        | Rx @"cpy ([a-d]) ([a-d])" [ v; r ] ->
            poke r (peek v)
            add "p" 1
        | Rx @"inc ([a-d])" [ r ] ->
            add r 1
            add "p" 1
        | Rx @"dec ([a-d])" [ r ] ->
            add r -1
            add "p" 1
        | Rx @"jnz (-?\d+) (-?\d+)" [ r; v ] ->
            if (int r) <> 0 then
                add "p" (int v)
            else
                add "p" 1
        | Rx @"jnz ([a-d]) (-?\d+)" [ r; v ] ->
            if (peek r) <> 0 then
                add "p" (int v)
            else
                add "p" 1
        | x -> huh x

        eval memory

let errata memory = 
    Array.set memory 2 1
    memory

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = "slow")>]
    let ``puzzle 1 is correct`` () = 
        Array.zeroCreate<int> 5 
        |> eval
        |> Array.head
        |> should equal 318117

    [<Fact(Skip = "very slow")>]
    let ``puzzle 2 is correct`` () = 
        Array.zeroCreate<int> 5 
        |> errata
        |> eval
        |> Array.head
        |> should equal 9227771

