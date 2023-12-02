module AdventOfCode.``2021``.``12``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let update table =
    function
    | [| k; v |] when Map.containsKey k table -> Map.add k (v :: (Map.find k table)) table
    | [| k; v |] -> Map.add k [ v ] table
    | x -> huh x

let parse input =
    let tokens = input |> Seq.map (Text.splitOn '-' >> Array.map Text.trim)
    let table = tokens |> Seq.fold update Map.empty
    tokens |> Seq.map Array.rev |> Seq.fold update table

let source = File.load 12 |> parse

let is_lower (s: string) = s = s.ToLower()

let traverse blocked table =
    let q =
        Map.find "start" table
        |> List.map (fun h -> h :: [ "start" ])
        |> System.Collections.Generic.Queue

    let mutable r = 0

    while q.Count > 0 do
        let path = q.Dequeue()

        for cave in Map.find (List.head path) table do
            match cave with
            | "start" -> ()
            | "end" when not (blocked cave path) -> r <- r + 1
            | _ when is_lower cave && blocked cave path -> ()
            | _ -> q.Enqueue(cave :: path)

    r


let blocked cave path =
    let counts =
        path
        |> List.filter is_lower
        |> List.countBy id
        |> List.filter
            (function
            | (_, c) -> c >= 2)

    match counts with
    | [] -> false
    | [ c, 2 ] when c <> cave -> false
    | _ -> true

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact>]
    let ``example 1`` () =
        let result =
            @"start-A
            start-b
            A-c
            A-b
            b-d
            A-end
            b-end"
            |> Text.splitOn nl
            |> parse
            |> traverse blocked


        result |> should equal 36

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = source |> traverse List.contains |> should equal 4792

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = source |> traverse blocked |> should equal 133360
