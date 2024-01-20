module AdventOfCode.``2023``.``09``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 09

let test =
    @"0 3 6 9 12 15
1 3 6 10 15 21
10 13 16 21 30 45"
    |> Text.splitOn nl

let parse input =
    input
    |> Seq.map (Text.splitOn ' ')
    |> Seq.map (Seq.map int  >> Seq.toList)


let input = parse test

let reduce input =
    input |> List.pairwise |> List.map (fun (a, b) -> a - b)

let rec eval input =
    if List.forall ((=) 0) input then
        0 :: input
    else
        let next = eval (reduce input)
        (List.head next + List.head input) :: input

source |> parse |> Seq.map eval |> Seq.sumBy List.head





type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact>]
    let ``puzzle 2 is correct`` () = ()
