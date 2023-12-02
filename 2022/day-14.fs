module AdventOfCode.``2022``.``14``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let source = File.load 14

let test =
    @"498,4 -> 498,6 -> 496,6
503,4 -> 502,4 -> 502,9 -> 494,9"
    |> Text.splitOn nl

let tokenize (line: string) =
    line.Split([| " -> "; "," |], System.StringSplitOptions.RemoveEmptyEntries)
    |> Seq.map int
    |> Seq.chunkBySize 2
    |> Seq.map (function
        | [| a; b |] -> (a, b)
        | x -> huh x)

let explode ((x1, y1), (x2, y2)) =
    let dx = sign (x2 - x1)
    let dy = sign (y2 - y1)

    if dx = 0 then
        [ for y in y1..dy..y2 -> (x1, y), '#' ]
    else
        [ for x in x1..dx..x2 -> (x, y1), '#' ]

let create scan =
    scan
    |> Seq.map tokenize
    |> Seq.map Seq.pairwise
    |> Seq.concat
    |> Seq.collect explode
    |> SparseGrid.ofSeq

let rec dropper coord goal filter (grid: SparseGrid.T) =
    match coord with
    | k when (goal grid k) -> None
    | (x, y) ->
        [ (x, y + 1)
          (x - 1, y + 1)
          (x + 1, y + 1) ]
        |> List.filter (filter grid)
        |> (function
        | [] ->
            grid[coord] <- 'O'
            Some(1, grid)
        | h :: _ -> dropper h goal filter grid)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        let grid = create source
        let abyss = grid.Keys |> Seq.maxBy snd |> snd |> (+) 2
        let enter = 500, 0

        let goal (_ : SparseGrid.T) (_ :int, y)  = y >= abyss 
        let filter (g : SparseGrid.T) = (g.ContainsKey >> not)

        Seq.unfold (dropper enter goal filter) grid |> Seq.sum |> should equal 779
        

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        let grid = create source
        let abyss = grid.Keys |> Seq.maxBy snd |> snd |> (+) 2
        let enter = 500, 0

        let goal (g : SparseGrid.T) =  g.ContainsKey
        let filter (g : SparseGrid.T) =
            function
            | (_, y) when y >= abyss -> false
            | k -> not (g.ContainsKey k)

        Seq.unfold (dropper enter goal filter) grid |> Seq.sum |> should equal 27426


