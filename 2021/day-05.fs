module AdventOfCode.``2021``.``05``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let parse =
    function
    | Rx "(\d+),(\d+) -> (\d+),(\d+)" [ x1; y1; x2; y2 ] -> ((int x1, int y1), (int x2, int y2))
    | x -> huh x

let source = File.loadWith parse 5

//let filter ((x1, y1), (x2, y2)) = x1 = x2 || y1 = y2

let lines =
    function
    | ((x1, y1), (x2, y2)) when x1 = x2 ->
        seq {
            for y3 in y1 .. (sign (y2 - y1)) .. y2 do
                (x1, y3)
        }
    | ((x1, y1), (x2, y2)) when y1 = y2 ->
        seq {
            for x3 in x1 .. (sign (x2 - x1)) .. x2 do
                (x3, y1)
        }
    | _ -> Seq.empty

let lines_with_diags =
    function
    | ((x1, y1), (x2, y2)) when x1 = x2 ->
        seq {
            for y3 in y1 .. (sign (y2 - y1)) .. y2 do
                (x1, y3)
        }
    | ((x1, y1), (x2, y2)) when y1 = y2 ->
        seq {
            for x3 in x1 .. (sign (x2 - x1)) .. x2 do
                (x3, y1)
        }
    | ((x1, y1), (x2, y2)) when (abs (x2 - x1)) = (abs (y2 - y1)) ->
        let s = abs (x2 - x1)
        let dx = sign (x2 - x1)
        let dy = sign (y2 - y1)

        seq {
            for i in 0 .. s do
                (x1 + i * dx, y1 + i * dy)
        }
    | x -> Seq.empty

let count_overlap lines source =
    source
    |> Seq.map lines
    |> Seq.concat
    |> Seq.countBy id
    |> Seq.filter (snd >> (<>) 1)
    |> Seq.length

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    let test =
        @"0,9 -> 5,9
    8,0 -> 0,8
    9,4 -> 3,4
    2,2 -> 2,1
    7,0 -> 7,4
    6,4 -> 2,0
    0,9 -> 2,9
    3,4 -> 1,4
    0,0 -> 8,8
    5,5 -> 8,2"

    [<Fact>]
    let ``test 1`` () =
        test
        |> Text.splitOn nl
        |> Seq.map (Text.trim >> parse)
        |> count_overlap lines
        |> should equal 5

    [<Fact>]
    let ``test 2`` () =
        test
        |> Text.splitOn nl
        |> Seq.map (Text.trim >> parse)
        |> count_overlap lines_with_diags
        |> should equal 12

    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source |> count_overlap lines |> should equal 5092


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source
        |> count_overlap lines_with_diags
        |> should equal 20484
