module AdventOfCode.``2016``.``19``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.text 19 |> int

let puzzle_1 n =
    let elfs = System.Collections.Generic.Queue<int * int>()

    for i in 1..n do
        elfs.Enqueue(i, 1)

    while elfs.Count > 1 do
        match elfs.Dequeue() with
        | (_, 0) -> ()
        | (e, g) ->
            let (_, g') = elfs.Dequeue()
            elfs.Enqueue(e, g + g')

    elfs.Dequeue() |> fst


let puzzle_2 n =
    log (float n) / log 3. |> int |> pown 3 |> (-) n



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source |> puzzle_1 |> should equal 1842613

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source |> puzzle_2 |> should equal 1424135
