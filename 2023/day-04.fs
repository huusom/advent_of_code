module AdventOfCode.``2023``.``04``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 04

let test =
    @"Card 1: 41 48 83 86 17 | 83 86  6 31 17  9 48 53
Card 2: 13 32 20 16 61 | 61 30 68 82 17 32 24 19
Card 3:  1 21 53 59 44 | 69 82 63 72 16 21 14  1
Card 4: 41 92 73 84 69 | 59 84 76 51 58  5 54 83
Card 5: 87 83 26 28 32 | 88 30 70 12 93 22 82 36
Card 6: 31 18 13 56 72 | 74 77 10 23 35 67 36 11"
    |> Text.splitOn nl

let parse line =
    let rx = System.Text.RegularExpressions.Regex @"(\d+|\|)"
    let tokens = Text.select rx line |> Seq.toList
    let i = List.findIndex ((=) "|") tokens

    let c = tokens[0] |> int
    let a = tokens[1 .. (i - 1)] |> List.map int
    let b = tokens[(i + 1) ..] |> List.map int

    c, a, b

let pointsOf (_, winning, numbers) =
    numbers
    |> List.filter (fun n -> List.contains n winning)
    |> List.length
    |> function
        | 0 -> 0
        | n -> pown 2 (n - 1)

let copiesOf (n, winning, numbers) =
    numbers
    |> List.filter (fun x -> List.contains x winning)
    |> List.length
    |> fun l -> List.init l ((+) n)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source |> Seq.map parse |> Seq.map pointsOf |> Seq.sum |> should equal 27845


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let input = source
        let length = Seq.length input
        let sums = Array.create length 1

        for current in input |> Seq.map parse do
            let card, _, _ = current

            current
            |> copiesOf
            |> List.filter (fun c -> c < length)
            |> List.iter (fun copy -> sums[copy] <- sums[copy] + sums[card - 1])

        sums |> Array.sum |> should equal 9496801
