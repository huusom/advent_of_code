module AdventOfCode.``2016``.``13``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open AdventOfCode.Lib
open Xunit


let source = File.text 13 |> int

let is_wall n (x, y) =
    System.Convert.ToString(x * x + 3 * x + 2 * x * y + y + y * y + n, 2)
    |> Seq.sumBy (int)
    |> fun c -> c % 2 = 0

let is_bound (w, h) (x, y) = x >= 0 && x < w && y >= 0 && y < h

let neighboors num size (x, y) =
    [ x - 1, y; x + 1, y; x, y - 1; x, y + 1 ]
    |> List.filter (is_bound size)
    |> List.filter (is_wall num)

let cost =
    function
    | (1, 1) -> 0
    | _ -> 1

let breadth_first start neighboors cost =
    let visited = System.Collections.Generic.Dictionary<int * int, int>()
    let queue = System.Collections.Generic.Queue<int * int>()

    visited.Add(start, cost start)
    queue.Enqueue(start)

    while queue.Count > 0 do
        let current = queue.Dequeue()
        let value = visited[current]

        for next in neighboors current |> Seq.filter (visited.ContainsKey >> not) do
            visited.Add(next, value + (cost next))
            queue.Enqueue(next)

    visited

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let start = 1, 1
        let num = 1350
        let size = 50, 50

        let v = breadth_first start (neighboors num size) cost
        v[31, 39] |> should equal 92


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let start = 1, 1
        let num = 1350
        let size = 50, 50

        breadth_first start (neighboors num size) cost
        |> Seq.filter (function
            | KeyValue(_, i) when i <= 50 -> true
            | _ -> false)
        |> Seq.length
        |> should equal 124
