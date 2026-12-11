#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

open System.Collections.Generic

let source = File.linesFor date |> array2D |> Array2D.map (int >> (+) -48)

let input =
    [ "1163751742"; "1381373672"; "2136511328"; "3694931569"; "7463417111"
      "1319128137"; "1359912421"; "3125421639"; "1293138521"; "2311944581" ]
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
      Cost = fun (x, y) -> input[y, x]
      Heuristics = fun (x, y) -> (w - x) + (h - y)
      Neighbors =
          fun (x, y) ->
              [ (x + 1, y); (x, y + 1) ] |> List.filter (fun (x, y) -> x < w && y < h) }

let createGraphx5 input =
    let w = Array2D.length2 input
    let h = Array2D.length1 input
    let w' = 5 * w
    let h' = 5 * h

    { Start = (0, 0)
      Goal = (w' - 1, h' - 1)
      Cost =
          fun (x, y) ->
              let v = Array2D.get input (y % h) (x % w) + y / h + x / w
              if v > 9 then v - 9 else v
      Heuristics = fun (x, y) -> (w' - x) + (h' - y)
      Neighbors =
          fun (x, y) ->
              [ (x + 1, y); (x, y + 1) ] |> List.filter (fun (x, y) -> x < w' && y < h') }

// https://www.redblobgames.com/pathfinding/a-star/implementation.html#python-astar
let a_star_search<'a when 'a: equality> (graph: Graph<'a>) =
    let visited = PriorityQueue<'a, int>()
    visited.Enqueue(graph.Start, 0)

    let cost = Dictionary<'a, int>()
    cost[graph.Start] <- 0

    let mutable found = false

    while not found && visited.Count > 0 do
        match visited.Dequeue() with
        | c when c = graph.Goal -> found <- true
        | c ->
            for n in graph.Neighbors c do
                let v = graph.Cost n
                let new_cost = cost[c] + v

                if not (cost.ContainsKey n) || new_cost < cost[n] then
                    cost[n] <- new_cost
                    let priority = new_cost + graph.Heuristics n
                    visited.Enqueue(n, priority)

    cost[graph.Goal]

// sanity: sample expectations (40 and 315)
let sample1 = input |> createGraph |> a_star_search
let sample2 = input |> createGraphx5 |> a_star_search

if sample1 <> 40 then failwithf "sample 1 = %i" sample1
if sample2 <> 315 then failwithf "sample 2 = %i" sample2

// 2021/15 [1]: 583
source |> createGraph |> a_star_search |> References.show date 1

// 2021/15 [2]: (old test was skipped; correct graph now)
source |> createGraphx5 |> a_star_search |> References.show date 2
