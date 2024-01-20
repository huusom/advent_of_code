module AdventOfCode.``2023``.``07``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 07

let compare (lookup: Map<char, int>) (weight: string -> int) h1 h2 =
    let w1 = weight h1
    let w2 = weight h2

    match w1 - w2 with
    | 0 ->
        let c1, c2 = Seq.zip h1 h2 |> Seq.skipWhile (fun (a, b) -> a = b) |> Seq.head
        lookup[c1] - lookup[c2]
    | i -> i

let solveWith compare input =
    let map =
        input
        |> Seq.map (Text.splitOn ' ')
        |> Seq.map (fun a -> a[0], (int a[1]))
        |> Map.ofSeq

    map.Keys
    |> Seq.sortWith compare
    |> Seq.mapi (fun i card -> (i + 1) * map[card])
    |> Seq.sum

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let lookup =
            "A, K, Q, J, T, 9, 8, 7, 6, 5, 4, 3, 2"
            |> Text.splitOn ','
            |> Seq.rev
            |> Seq.mapi (fun i c -> (Text.trim c)[0], i)
            |> Map.ofSeq

        let weight hand =
            hand
            |> Seq.groupBy id
            |> Seq.map (snd >> Seq.length)
            |> Seq.sortDescending
            |> List.ofSeq
            |>

            function
                | [ 5 ] -> 6
                | [ 4; 1 ] -> 5
                | [ 3; 2 ] -> 4
                | [ 3; 1; 1 ] -> 3
                | [ 2; 2; 1 ] -> 2
                | [ 2; 1; 1; 1 ] -> 1
                | _ -> 0

        source |> solveWith (compare lookup weight) |> should equal 246163188


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let lookup =
            "A, K, Q, T, 9, 8, 7, 6, 5, 4, 3, 2, J"
            |> Text.splitOn ','
            |> Seq.rev
            |> Seq.mapi (fun i c -> (Text.trim c)[0], i)
            |> Map.ofSeq

        let weight (hand: string) =
            let newChar =
                hand
                |> Seq.filter ((<>) 'J')
                |> Seq.countBy id
                |> function
                    | s when Seq.isEmpty s -> 'A'
                    | s -> s |> Seq.maxBy snd |> fst

            hand.Replace('J', newChar)
            |> Seq.countBy id
            |> Seq.map snd
            |> Seq.sortDescending
            |> List.ofSeq
            |>

            function
                | [ 5 ] -> 6
                | [ 4; 1 ] -> 5
                | [ 3; 2 ] -> 4
                | [ 3; 1; 1 ] -> 3
                | [ 2; 2; 1 ] -> 2
                | [ 2; 1; 1; 1 ] -> 1
                | _ -> 0

        source |> solveWith (compare lookup weight) |> should equal 245794069

