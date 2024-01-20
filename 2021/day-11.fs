module AdventOfCode.``2021``.``11``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let parse input =
    input |> Seq.map (Text.trim >> Seq.map (int >> (+) -48)) |> array2D

let source = File.load 11 |> parse


let size input = (Array2D.length2 input - 1), Array2D.length1 input - 1
let inline add a b = (fst a + fst b), (snd a + snd b)

let inline clamp (w, h) (x, y) =
    if x >= 0 && x <= w && y >= 0 && y <= h then
        Some(x, y)
    else
        None


let empty = Array2D.zeroCreate<int> 10 10

let deltas =
    [ for x in -1 .. 1 do
          for y in -1 .. 1 do
              if (x, y) <> (0, 0) then x, y ]


let get input (x, y) = Array2D.get input y x

let inc input (x, y) =
    Array2D.set input y x (1 + get input (x, y))
    input

let flashers prev (input: int [,]) =
    let w, h = size input

    [ for x in 0 .. w do
          for y in 0 .. h do
              let p = (x, y)

              if get input p > 9 && not (List.contains p prev) then
                  yield (x, y) ]

let cascade input (x, y) =
    let sz = size input

    deltas |> List.map (add (x, y)) |> List.choose (clamp sz) |> List.fold inc input

let print printer (input, count) =
    let w, h = size input

    seq { for y in 0 .. h -> input.[y, 0..] |> Array.map ((+) 48 >> char) |> System.String }
    |> String.concat System.Environment.NewLine
    |> printer

    (input, count)

let rec update prev input =
    //printfn "%s" (print input)
    //printfn ""
    match flashers prev input with
    | [] -> input
    | fl -> fl |> Seq.fold cascade input |> update (fl @ prev)

let next input =
    let i =
        input
        |> Array2D.map ((+) 1)
        |> (update [])
        |> Array2D.map (fun v -> if v > 9 then 0 else v)

    let c =
        seq {
            for i in 0 .. (Array2D.length1 input - 1) do
                input.[i, *]
                |> Array.sumBy
                    (function
                    | 0 -> 1
                    | _ -> 0)
        }
        |> Seq.sum

    c, i

let find input =
    let mutable n = next input
    let mutable c = 0

    while (snd n) <> empty do
        n <- next (snd n)
        c <- c + 1

    c + 1


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        [ 0 .. 100 ]
        |> List.mapFold (fun state _ -> next state) source
        |> fst
        |> Seq.sum
        |> should equal 1640

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = source |> find |> should equal 312
