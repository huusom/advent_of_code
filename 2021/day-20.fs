module AdventOfCode.``2021``.``20``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let prep (input: 'a []) =
    let index = input.[0] |> Seq.toArray
    let image = input.[2..] |> array2D
    index, image, 0


let source = File.load 20 |> Seq.toArray |> prep

let input =
    @"..#.#..#####.#.#.#.###.##.....###.##.#..###.####..#####..#....#..#..##..###..######.###...####..#..#####..##..#.#####...##.#.#..#.##..#.#......#.###.######.###.####...#.##.##..#..#..#####.....#.#....###..#.##......#.....#..#..#..##..#...##.######.####.####.#.#...#.......#..#.#.#...####.##.#......#..#...##.#.##..#...##.#.##..###.#......#.#.......#.#.#.####.###.##...#.....####.#..#..#.##.#....##..#.####....##...##..#...#......#.#.......#.......##..####..#...#.#.#...##..#.#..###..#####........#..####......#..#

#..#.
#....
##..#
..#..
..###"
    |> Text.splitOn nl
    |> prep

let deltas =
    [ for y in -1 .. 1 do
          for x in -1 .. 1 do
              x, y ]

let powers =
    [ for i in 8 .. -1 .. 0 do
          pown 2 i ]

let value =
    function
    | '.' -> 0
    | _ -> 1

let add a b = (fst a + fst b), (snd a + snd b)

let defaultGet image defaultValue (x, y) =
    if x < 0
       || x >= (Array2D.length2 image)
       || y < 0
       || y >= (Array2D.length1 image) then
        defaultValue
    else
        Array2D.get image y x


let slice (index, image) coord border =
    deltas
    |> List.map (add coord)
    |> List.map (defaultGet image border)
    |> List.map value
    |> List.map2 (*) powers
    |> List.sum
    |> Array.get index


let enhance (index, image, gen) =
    let h = Array2D.length1 image
    let w = Array2D.length2 image

    let border =
        index
        |> if gen % 2 = 0 then
               Array.head
           else
               Array.last

    let image' =
        seq {
            for y in -1 .. w do
                seq {
                    for x in -1 .. h do
                        yield slice (index, image) (x, y) border
                }
        }
        |> array2D

    index, image', (gen + 1)

let count (_, image,_) =
    let h = Array2D.length1 image - 1
    let w = Array2D.length2 image - 1

    seq {
        for y in 0 .. w do
            for x in 0 .. h do
                yield Array2D.get image y x
    }
    |> Seq.sumBy value

let print (_, image: char [,],_) =
    seq {
        for y in 0 .. (Array2D.length1 image - 1) do
            image.[y, *]
    }
    |> Seq.map (System.String)
    |> Seq.iter (printfn "%s")
    

let _, i, g = source |> enhance |> enhance 


5718
5796

0 % 2
1 % 2
2 % 2












type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = ()
