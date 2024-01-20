module AdventOfCode.``2023``.``06``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 06
let test = @"Time:      7  15   30
Distance:  9  40  200" |> Text.splitOn nl 

let parse input =
    input 
    |> Seq.toList
    |> List.map (Text.splitOnRemoveEmpty ' ' >> Seq.tail ) 

let eval time distance =
    seq { 0L .. (time - 1L )}
    |> Seq.sumBy (fun a -> if (a * (time - a))> distance then 1L else 0L )


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact()>]
    let ``puzzle 1 is correct`` () = 
        source 
        |> parse 
        |> List.map (Seq.map int64)
        |> fun l -> Seq.map2 eval l[0] l[1]
        |> Seq.reduce (*)
        |> should equal 1710720L


    [<Fact()>]
    let ``puzzle 2 is correct`` () = 
        source
        |> parse
        |> List.map (String.concat "" >> int64)
        |> fun l -> eval l[0] l[1]
        |> should equal 35349468L


