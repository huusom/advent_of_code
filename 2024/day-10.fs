module AdventOfCode.``2024``.``10``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let to_int_grid input =
    input |> Grid.ofStrings |> Array2D.map (fun c -> (int c) - 48)

let initial grid =
    grid |> Grid.coords |> Seq.filter (fun l -> (Grid.get grid l) = 0)

let moves grid n path =
    match path with
    | hd :: _ ->
        Grid.neighbors grid hd
        |> List.filter (fun l -> (Grid.get grid l) = n)
        |> List.map (fun e -> e :: path)
    | _ -> []

let trailheads grid =
    let q = System.Collections.Generic.PriorityQueue<(int * int) list, int>()

    grid |> initial |> Seq.map List.singleton |> Seq.iter (fun l -> q.Enqueue(l, 0))
    let mutable trails = []: ((int * int) * (int * int)) list

    while q.Count > 0 do
        match q.TryDequeue() with
        | false, _, _ -> ()
        | _, path, 9 ->
            let a = List.last path
            let b = List.head path
            trails <- (a, b) :: trails
        | _, path, p ->
            let n = p + 1
            path |> (moves grid n) |> Seq.iter (fun i -> q.Enqueue(i, n))

    trails

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        File.load 10
        |> to_int_grid
        |> trailheads
        |> List.groupBy fst
        |> List.map (fun (a, b) -> a, b |> List.distinct |> List.length)
        |> List.sumBy snd
        |> should equal 557


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        File.load 10 |> to_int_grid |> trailheads |> List.length |> should equal 1062
