module AdventOfCode.``2016``.``02``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 2

let test = [ "ULL"; "RRDDD"; "LURDL"; "UUUUD" ]

let pad1 = [ "123"; "456"; "789" ] |> array2D

let pad2 =
    [ "  1  "
      " 234 "
      "56789"
      " ABC "
      "  D  " ]
    |> array2D


let password pad input =
    let w = Array2D.length1 pad
    let h = Array2D.length2 pad
    let get (x, y) = pad.[y, x]

    let i =
        seq {
            for x in 0 .. (w - 1) do
                for y in 0 .. (h - 1) do
                    if get (x, y) = '5' then yield (x, y)
        }
        |> Seq.head

    let canMove (x, y) =
        x >= 0
        && x < w
        && y >= 0
        && y < h
        && (get (x, y) <> ' ')

    let move (x, y) d =
        match d with
        | 'U' -> (x, y - 1)
        | 'L' -> (x - 1, y)
        | 'R' -> (x + 1, y)
        | _ -> (x, y + 1)
        |> fun p -> if canMove p then p else (x, y)

    input
    |> Seq.scan (Seq.fold move) i
    |> Seq.tail
    |> Seq.map get
    |> Seq.toArray
    |> System.String


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        password pad1 source |> should equal "19636"

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        password pad2 source |> should equal "3CC43"
