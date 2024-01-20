module AdventOfCode.``2016``.``17``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 17

let md5 = System.Security.Cryptography.MD5.Create()

let doors = "UDLR" |> Seq.toArray

let is_door i =
    function
    | 'b'
    | 'c'
    | 'd'
    | 'e'
    | 'f' -> Some(doors[i])
    | _ -> None

let next (current: string) =
    current
    |> System.Text.Encoding.ASCII.GetBytes
    |> md5.ComputeHash
    |> Seq.map (fun x -> x.ToString("x2"))
    |> System.String.Concat
    |> Seq.take 4
    |> Seq.mapi is_door
    |> Seq.choose id

let move (x, y) =
    function
    | 'U' when y > 0 -> Some((x, y - 1), "U")
    | 'D' when y < 3 -> Some((x, y + 1), "D")
    | 'R' when x < 3 -> Some((x + 1, y), "R")
    | 'L' when x > 0 -> Some((x - 1, y), "L")
    | _ -> None

let navigate (coord, hash) =
    hash |> next |> Seq.choose (move coord) |> Seq.map (fun (p, x) -> (p, hash + x))

let bfs hash state eval =
    let start = 0, 0

    let q = System.Collections.Generic.PriorityQueue<(int * int) * string, int>()
    let mutable goal = state
    q.Enqueue((start, hash), hash.Length)

    while q.Count > 0 do
        for n in navigate (q.Dequeue()) do
            let ((x, y), h) = n

            if x = 3 && y = 3 then
                goal <- eval goal h
            else
                q.Enqueue(n, h.Length)

    goal


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        bfs "yjjvjgan" None (fun s h -> if Option.isNone s then Some(h.Substring(8)) else s)
        |> should equal (Some "RLDRUDRDDR")


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        bfs "yjjvjgan" 0 (fun s h -> max s (h.Length - 8)) |> should equal 498
