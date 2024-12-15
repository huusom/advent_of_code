module AdventOfCode.``2024``.``06``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections
open FSharp.Collections.ParallelSeq

let source = File.load 06

let patternFail x = failwithf "Unmatched pattern for: %A" x

let init grid heading = heading, (Grid.find grid heading)

let find grid loc =
    if Grid.inside grid loc then
        Some(loc, Grid.get grid loc)
    else
        None

let next g =
    match g with
    | '^', (x, y) -> (x, y - 1)
    | 'v', (x, y) -> (x, y + 1)
    | '<', (x, y) -> (x - 1, y)
    | '>', (x, y) -> (x + 1, y)
    | x -> patternFail x

let turn heading =
    let directions = [| '^'; '>'; 'v'; '<' |]
    ((Array.findIndex ((=) heading) directions) + 1) % 4 |> Array.get directions

let move (h, l) =
    function
    | _, '#' -> (turn h), l
    | loc, _ -> h, loc

let try_move grid guard =
    guard
    |> next
    |> find grid
    |> Option.map (move guard)
    |> Option.map (fun g -> g, g)

let test = 
    @"....#.....
.........#
..........
..#.......
.......#..
..........
.#..^.....
........#.
#.........
......#..." |> Text.splitOn nl 

let grid = Grid.ofStrings test 
let guard = init grid '^'
let obstacles = 
    Seq.unfold (try_move grid) guard 
    |> Seq.map next 
    |> Seq.distinct
    |> Seq.filter (Grid.inside grid)
    |> Seq.filter (fun l -> Grid.get grid l <> '#')

let o = Seq.item 0 obstacles



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let grid = File.load 06 |> Grid.ofStrings
        let guard = init grid '^'

        Seq.unfold (try_move grid) guard
        |> Seq.distinctBy snd
        |> Seq.length
        |> should equal 5409


    [<Fact>]
    let ``puzzle 2 is correct`` () = Assert.Fail "Not solved yet!"
