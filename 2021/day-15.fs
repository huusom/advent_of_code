module AdventOfCode.``2021``.``15``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open System.Collections.Generic

let source = File.load 15 |> array2D |> Array2D.map (int >> (+) -48)

let input =
    @"1163751742
1381373672
2136511328
3694931569
7463417111
1319128137
1359912421
3125421639
1293138521
2311944581"
    |> Text.splitOn nl
    |> Seq.map Text.trim
    |> array2D
    |> Array2D.map (int >> (+) -48)

type Graph<'a when 'a: equality> =
    { Start: 'a
      Goal: 'a
      Cost: 'a -> int
      Heuristics: 'a -> int
      Neighbors: 'a -> 'a list }

let createGraph input =
    let w = Array2D.length2 input
    let h = Array2D.length1 input

    { Start = (0, 0)
      Goal = (w - 1, h - 1)
      Cost = fun (x, y) -> input.[y, x]
      Heuristics = fun (x, y) -> w - x + h - y
      Neighbors = fun (x, y) -> [ x + 1, y; x, y + 1 ] |> List.filter (fun (x, y) -> x < w && y < h) }

let createGraphx5 input =
    let w = Array2D.length2 input
    let h = Array2D.length1 input
    let w' = 5 * w
    let h' = 5 * h

    { Start = (0, 0)
      Goal = (w' - 1, h' - 1)
      Cost =
          fun (x, y) ->
              let v = (Array2D.get input (y % w) (x % w) + y / w + x / h)
              if v > 9 then v - 9 else v
      Heuristics = fun (x, y) -> w - x + h - y
      Neighbors = fun (x, y) -> [ x + 1, y; x, y + 1 ] |> List.filter (fun (x, y) -> x < w' && y < h') }


// https://www.redblobgames.com/pathfinding/a-star/implementation.html#python-astar
let a_star_search<'a when 'a: equality> (graph: Graph<'a>) =
    let visitied = PriorityQueue<'a, int>()
    visitied.Enqueue(graph.Start, 0)

    let cost = Dictionary<'a, int>()
    cost.[graph.Start] <- 0

    let mutable found = false

    while not found && visitied.Count > 0 do
        match visitied.Dequeue() with
        | c when c = graph.Goal -> found <- true
        | c ->
            for n in graph.Neighbors c do
                let v = graph.Cost n
                let new_cost = cost.[c] + v

                if not (cost.ContainsKey n) || new_cost < cost.[n] then

                    cost.[n] <- new_cost
                    let priority = new_cost + graph.Heuristics n
                    visitied.Enqueue(n, priority)

    cost.[graph.Goal]

// https://www.redblobgames.com/pathfinding/a-star/implementation.html#python-dijkstra
let dijkstra_search<'a when 'a: equality and 'a: comparison> (g: Graph<'a>) =
    let q = PriorityQueue()
    q.Enqueue(g.Start, 0)

    let cost = Dictionary<'a, int>()
    cost.Add(g.Start, 0)

    let mutable found = false

    while q.Count > 0 && not found do
        match q.Dequeue() with
        | current when current = g.Goal -> found <- true
        | current ->
            for next in g.Neighbors current do
                let new_cost = cost.[current] + g.Cost next

                if not (cost.ContainsKey next) || new_cost < cost.[next] then

                    cost.[next] <- new_cost
                    q.Enqueue(next, new_cost)


    cost.[g.Goal]

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Theory>]
    [<InlineData(false, false)>]
    [<InlineData(false, true)>]
    [<InlineData(true, false)>]
    [<InlineData(true, true)>]
    let examples (p1, dikstra) =
        match (p1, dikstra) with
        | true, false -> input |> createGraph |> a_star_search |> should equal 40
        | true, true -> input |> createGraph |> dijkstra_search |> should equal 40
        | false, false -> input |> createGraphx5 |> a_star_search |> should equal 315
        | false, true -> input |> createGraphx5 |> dijkstra_search |> should equal 315

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let g = source |> createGraph
        g |> a_star_search |> should equal 583
        g |> dijkstra_search |> should equal 583

    [<Fact(Skip = "I cant get this to work.!")>]
    let ``puzzle 2 is correct`` () =
        let g = input |> createGraphx5
        g |> a_star_search |> should equal 2927
        g |> dijkstra_search |> should equal 2927
