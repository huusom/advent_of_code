module AdventOfCode.``2021``.``13``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 13

let dots =
    Seq.take 897 source
    |> Seq.map
        (function
        | Rx "(\d+),(\d+)" [ x; y ] -> (int x), (int y)
        | x -> huh x)

let left v (x, y) = if x < v then (x, y) else (2 * v - x, y)
let right h (x, y) = if y < h then (x, y) else (x, 2 * h - y)

let actions =
    source
    |> Seq.skip 898
    |> Seq.map
        (function
        | Rx "fold along x=(\d+)" [ v ] -> left (int v)
        | Rx "fold along y=(\d+)" [ h ] -> right (int h)
        | x -> huh x)

let fold dots f = dots |> Seq.map f |> Seq.distinct

let print dots =
    let (w, _) = dots |> Seq.maxBy fst
    let (_, h) = dots |> Seq.maxBy snd

    let matrix = Array2D.init (h + 1) (w + 1) (fun _ _ -> '.')
    dots |> Seq.iter (fun (x, y) -> matrix.[y, x] <- '#')

    seq { 0 .. h }
    |> Seq.map (fun i -> System.String(matrix.[i, *]))
    |> String.concat System.Environment.NewLine


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        actions |> Seq.take 1 |> Seq.fold fold dots |> Seq.length |> should equal 770

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let exptected =
            [ "####.###..#..#.####.#....###..###..###."
              "#....#..#.#..#.#....#....#..#.#..#.#..#"
              "###..#..#.#..#.###..#....#..#.###..#..#"
              "#....###..#..#.#....#....###..#..#.###."
              "#....#....#..#.#....#....#....#..#.#.#."
              "####.#.....##..####.####.#....###..#..#" ]
            |> String.concat System.Environment.NewLine

        actions |> Seq.fold fold dots |> print |> should equal exptected
