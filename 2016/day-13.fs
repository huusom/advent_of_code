module AdventOfCode.``2016``.``13``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 13

module Grid =
    type Grid = char [,]

    let size (grid: Grid) =
        (Array2D.length2 grid), (Array2D.length1 grid)

    let rows (grid: Grid) =
        let (_, h) = size grid
        seq { for y in 0 .. (h - 1) -> grid[y, *] }

    let columns (grid: Grid) =
        let (w, _) = size grid
        seq { for x in + 0 .. (w - 1) -> grid[*, x] }

    let debug (grid: Grid) =
        grid
        |> rows
        |> Seq.iter (
            Seq.map (sprintf "%O")
            >> String.concat "\u2009"
            >> printfn "%s"
        )

        grid

    let init width height initializer =
        Array2D.init height width (fun y x -> initializer x y) :> Grid

    let get (grid: Grid) (x, y) = Array2D.get grid y x

    let set (grid: Grid) (x, y) c =
        Array2D.set grid y x c
        grid

let rec countBits n =
    if n = 0 then
        0
    else
        1 + countBits (n &&& (n - 1))

let location number x y =
    let bits = countBits (x * x + 3 * x + 2 * x * y + y + y * y + number)
    if (bits &&& 1) = 1 then '#' else '.'


let g = Grid.init 10 7 (location 10) |> Grid.debug


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = ()
