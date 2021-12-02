module AdventOfCode.``2015``.``18``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools
open AdventOfCode.Tools.Math

let source = File.load 18

let fixCorners (game : Conway2D.Board) = 
    game.State.[0,0] <- '#'
    game.State.[game.Width - 1, 0] <- '#'
    game.State.[game.Width - 1, game.Height - 1] <- '#'
    game.State.[0, game.Height - 1] <- '#'
    game

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> array2D
        |> Conway2D.init
        |> Conway2D.iter 100 id
        |> Conway2D.count
        |> Seq.find (fst >> (=) '#')
        |> snd
        |> should equal 814

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () =
        source
        |> array2D
        |> Conway2D.init
        |> fixCorners
        |> Conway2D.iter 100 fixCorners
        |> Conway2D.count
        |> Seq.find (fst >> (=) '#')
        |> snd
        |> should equal 924
