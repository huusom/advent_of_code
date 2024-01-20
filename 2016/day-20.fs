module AdventOfCode.``2016``.``20``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"../Lib/references.fsx"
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

let parse =
    function
    | Rx @"(\d+)-(\d+)" [ a; b ] -> Some(uint32 a, uint32 b)
    | _ -> None

let rec reduce pairs =
    let rec eval =
        function
        | (a, b) :: (c, d) :: [] when (b + 1u) >= c -> [ a, (max b d) ]
        | (a, b) :: (c, d) :: tl when (b + 1u) >= c -> (a, (max b d)) :: (eval tl)
        | hd :: tl -> hd :: (eval tl)
        | one -> one

    let pairs' = pairs |> eval

    if pairs'.Length = pairs.Length then
        pairs' |> List.take (pairs'.Length - 1)
    else
        reduce pairs'




type Test(output: Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.choose parse
        |> Seq.sortBy fst 
        |> Seq.toList 
        |> reduce
        |> List.head 
        |> snd 
        |> (+) 1u 
        |> should equal 14975795u


    [<Fact>]
    let ``puzzle 2 is correct`` () = 
        source
        |> Seq.choose parse
        |> Seq.sortBy fst 
        |> Seq.toList 
        |> reduce
        |> List.reduce (fun (c, m) (a, b) -> (c + a - m - 1u), b) 
        |> fst 
        |> should equal 101u 


