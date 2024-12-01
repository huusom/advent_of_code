module AdventOfCode.``2024``.``01``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 01

let test = 
    @"3   4
4   3
2   5
1   3
3   9
3   3"  |> Text.splitOn nl 

let parse input =
    input
    |> Seq.map (function | Rx @"(\d+)\s+(\d+)" [Int a; Int b] -> (a, b) | x -> huh x)


let solve_1 (l, r) = 
    List.zip (List.sort l) (List.sort r)
    |> List.sumBy (fun (a,b) -> abs(a-b))

let solve_2 (l,r) = 
    let r' = List.countBy id r 
    l
    |> List.choose (fun x -> List.tryFind (fst >> (=) x) r') 
    |> List.sumBy (fun (a,b) -> a*b)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact()>]
    let ``puzzle 1 is correct`` () = 
        source
        |> parse 
        |> Seq.toList 
        |> List.unzip 
        |> solve_1
        |> should equal 2970687


    [<Fact()>]
    let ``puzzle 2 is correct`` () = 
        source
        |> parse 
        |> Seq.toList 
        |> List.unzip 
        |> solve_2
        |> should equal 23963899
