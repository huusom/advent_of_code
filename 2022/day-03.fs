module AdventOfCode.``2022``.``03``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 3

let eval c =
    if c >= 'a' && c <= 'z' then
        (int c) - 96
    else
        (int c) - 65 + 27


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.map (fun s -> Text.splitAt (s.Length / 2) s)
        |> Seq.map (fun (l, r) -> Set.intersect (Set.ofSeq l) (Set.ofSeq r))
        |> Seq.concat
        |> Seq.sumBy eval
        |> should equal 7817


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.chunkBySize 3
        |> Seq.map (Seq.map Set.ofSeq >> Set.intersectMany)
        |> Seq.concat
        |> Seq.sumBy eval
        |> should equal 2444
