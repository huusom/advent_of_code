#load "references.fsx"

open AdventOfCode.Tools
open AdventOfCode.Tools.Math

let game =
    @".#.#.#
...##.
#....#
..#...
#.#..#
####.."
    |> split '\n'
    |> array2D
    |> Conway2D.init
    

let fixCorners (game : Conway2D.Board) = 
    game.State.[0,0] <- '#'
    game.State.[game.Width - 1, 0] <- '#'
    game.State.[game.Width - 1, game.Height - 1] <- '#'
    game.State.[0, game.Height - 1] <- '#'
    game

game
|> fixCorners
|> Conway2D.iter 5 (fixCorners >> Conway2D.print)
|> Conway2D.count
|> Seq.toList



(min)