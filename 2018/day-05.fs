module AdventOfCode.``2018``.``05``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.text 05 

let test = "dabAcCaCBAcCcaDA"  

let rec reduce x = 
    function 
    | a::b::tl when a <> b && (System.Char.ToLower a) = (System.Char.ToLower b) -> reduce x tl 
    | a :: tl -> reduce (a::x ) tl 
    | _ -> x


let solve input  = 
    let mutable polymers = input |> Seq.toList 
    let mutable units = 0 

    while units <> (List.length polymers) do 
        units <- List.length polymers
        polymers <- reduce [] polymers

    units 

let remove polymer a  = 
    let A = System.Char.ToUpper a 
    polymer |> Seq.filter (fun c -> c <> a && c <> A)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        source
        |> solve
        |> should equal 11108 

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        [ byte 'a' .. byte 'z' ]
        |> Seq.map char 
        |> Seq.map (remove source)
        |> Seq.map solve
        |> Seq.min
        |> should equal 5094

