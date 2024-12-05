module AdventOfCode.``2024``.``05``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let parse (rules, updates) =
    function
    | Rx @"(\d+)\|(\d+)" [ Int a; Int b ] -> (a, b) :: rules, updates
    | s when System.String.IsNullOrWhiteSpace s -> (rules, updates)
    | s -> (rules, (s |> Text.splitOn ',' |> Array.map (int)) :: updates)


let is_valid updates (p0, p1) =
    let tryFind p = Array.tryFindIndex ((=) p) updates

    match (tryFind p0), (tryFind p1) with
    | None, _
    | _, None -> true
    | (Some i0), (Some i1) -> i0 < i1

let validate rules update = rules |> List.forall (is_valid update)

let middle a = Array.get a (Array.length a) / 2

let orderBy rules p0 p1 =
    if List.exists ((=) (p0, p1)) rules then -1
    elif List.exists ((=) (p1, p0)) rules then 1
    else 0

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    let rules, updates = File.load 5 |> Seq.fold parse ([], [])

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        updates
        |> List.filter (validate rules)
        |> List.sumBy middle
        |> should equal 6384

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        updates
        |> List.filter (validate rules >> not)
        |> List.map (Array.sortWith (orderBy rules))
        |> List.sumBy middle
        |> should equal 5353
