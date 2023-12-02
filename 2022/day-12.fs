module AdventOfCode.``2022``.``12``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let source = File.load 12

let test =
    @"Sabqponm
abcryxxl
accszExk
acctuvwj
abdefghi"
    |> Text.splitOn nl

let move (g: char [,]) f t =
    let valueOf p =
        match Grid.get g p with
        | 'E' -> int 'z'
        | 'S' -> int 'a'
        | c -> int c

    let d = (valueOf t) - (valueOf f)

    if d > 1 then None else Some 1


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let g = Grid.ofStrings source

        let f = Grid.find g 'S'
        let t = Grid.find g 'E'

        Grid.astarSearch g move f t
        |> Option.map List.length
        |> should equal (Some 440)


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let g = Grid.ofStrings source

        let t = Grid.find g 'E'

        g
        |> Grid.coords
        |> Seq.filter (fun p -> (Grid.get g p) = 'a')
        |> Seq.choose (fun f ->
            Grid.astarSearch g move f t
            |> Option.map List.length)
        |> Seq.min
        |> should equal 439
