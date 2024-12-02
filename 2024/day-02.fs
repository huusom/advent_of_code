module AdventOfCode.``2024``.``02``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source () = 
    File.load 02
    |> Seq.map (Text.splitOn ' ' >> Array.map (int) >> Array.toList)

let isSafe levels  = 
    let deltas = levels |> List.pairwise |> List.map (fun (a,b) -> b - a)
    ((List.forall (fun x -> x < 0) deltas) || (List.forall (fun x -> x > 0) deltas)) && (List.forall (fun x -> (abs x) >=1 && (abs x) <= 3) deltas)

let withDampener levels = 
    seq {
        yield levels
        for i in 0..(List.length levels - 1) do 
            yield List.removeAt i levels 
    } 
    |> Seq.exists isSafe



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact()>]
    let ``puzzle 1 is correct`` () = 
        source ()       
        |> Seq.filter isSafe
        |> Seq.length
        |> should equal 490

    [<Fact()>]
    let ``puzzle 2 is correct`` () =
        source ()
        |> Seq.filter withDampener
        |> Seq.length
        |> should equal 536    

