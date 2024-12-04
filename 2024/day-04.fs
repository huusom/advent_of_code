module AdventOfCode.``2024``.``04``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let add a b = (fst a + fst b), (snd a + snd b)

let find_xmas neighboors test grid =
    grid
    |> Grid.coords
    |> Seq.collect (fun p -> Seq.map (List.map (add p)) neighboors)
    |> Seq.map (List.filter (Grid.inside grid))
    |> Seq.map (List.map (Grid.get grid))
    |> Seq.filter test


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let lookup =
            seq {
                let deltas = [ 0..3 ]
                yield deltas |> List.map (fun d -> (d, 0))
                yield deltas |> List.map (fun d -> (-d, 0))
                yield deltas |> List.map (fun d -> (0, d))
                yield deltas |> List.map (fun d -> (0, -d))
                yield deltas |> List.map (fun d -> (-d, -d))
                yield deltas |> List.map (fun d -> (d, -d))
                yield deltas |> List.map (fun d -> (-d, d))
                yield deltas |> List.map (fun d -> (d, d))
            }
            |> Seq.cache

        let is_xmas =
            function
            | [ 'X'; 'M'; 'A'; 'S' ]
            | [ 'S'; 'A'; 'M'; 'X' ] -> true
            | _ -> false

        File.load 04
        |> Grid.ofStrings
        |> find_xmas lookup is_xmas
        |> Seq.length
        |> fun l -> l / 2
        |> should equal 2639

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let lookup = [ 0, 0; 2, 0; 1, 1; 0, 2; 2, 2 ] |> Seq.singleton

        let is_xmas =
            function
            | [ 'M'; 'S'; 'A'; 'M'; 'S' ]
            | [ 'M'; 'M'; 'A'; 'S'; 'S' ]
            | [ 'S'; 'S'; 'A'; 'M'; 'M' ]
            | [ 'S'; 'M'; 'A'; 'S'; 'M' ] -> true
            | _ -> false

        File.load 04
        |> Grid.ofStrings
        |> find_xmas lookup is_xmas
        |> Seq.length
        |> should equal 2005
