module AdventOfCode.``2016``.``20``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"..\Lib\references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 20

let test =
    @"5-8
0-2
4-7"
    |> Text.splitOn '\n'

let parse input =
    input
    |> Seq.map (Text.splitOn '-')
    |> Seq.choose (function
        | [| a; b |] -> Some((uint32 a), (uint32 b))
        | _ -> None)
    |> Seq.sortBy fst
    |> Seq.toArray


let reduce items (a, b) =
    match items with
    | [] -> [ a, b ]
    | (a', b') :: rst ->
        printfn "%A %A" (a', b') (a, b)
        if (b' + 1u) >= a then
            (a', (max b b')) :: rst
        else
            (a, b) :: (a', b') :: rst


source
|> parse
|> Seq.fold reduce []
|> Seq.take 3




type Test(output: Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> parse
        |> Seq.fold reduce []
        |> Seq.last
        |> snd
        |> (+) 1u
        |> should equal 14975795u



    [<Fact>]
    let ``puzzle 2 is correct`` () = ()
