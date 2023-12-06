module AdventOfCode.``2023``.``03``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open System.Text.RegularExpressions

let source = File.load 03

let test =
    @"467..114..
...*......
..35..633.
......#...
617*......
.....+.58.
..592.....
......755.
...$.*....
.664.598.."
    |> Text.splitOn nl

let findNumbers input =
    let rx = Regex "\\d+"

    input
    |> Seq.mapi (fun i l -> rx.Matches l |> Seq.map (fun m -> m.Index, i, m.Value))
    |> Seq.concat

let matrix = array2D test


let neighboors matrix (x, y, number: string) =
    let y_min = max 0 (y - 1)
    let y_max = min (Array2D.length2 matrix) (y + 1)
    let x_min = max 0 (x - 1)
    let x_max = min (Array2D.length1 matrix) (x + number.Length)
    matrix[y_min..y_max, x_min..x_max]


let isValid (slice: char[,]) =
    seq {
        for i in 0 .. (Array2D.length1 slice - 1) do
            yield! slice[i, *]
    }
    |> Seq.forall (function
        | '.' -> true
        | c when System.Char.IsDigit c -> true
        | _ -> false)
    |> not

let chooseGear m (x, y, number: string) =
    let n = int number
    let y_min = max 0 (y - 1)
    let x_min = max 0 (x - 1)
    let y_max = min (Array2D.length2 m - 1) (y + 1)
    let x_max = min (Array2D.length1 m - 1) (x + number.Length)

    seq {
        for y' in y_min..y_max do
            for x' in x_min..x_max do
                if m[y', x'] = '*' then
                    yield (x', y')
    }
    |> Seq.map (fun c -> c, n)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let m = array2D source

        source
        |> findNumbers
        |> Seq.filter (neighboors m >> isValid)
        |> Seq.map (fun (_, _, n) -> int n)
        |> Seq.sum
        |> should equal 522726




    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let m = array2D source

        source
        |> findNumbers
        |> Seq.collect (chooseGear m)
        |> Seq.groupBy fst
        |> Seq.filter (snd >> Seq.length >> (=) 2)
        |> Seq.map snd
        |> Seq.map (Seq.map snd >> Seq.reduce (*))
        |> Seq.sum
        |> should equal 81721933
