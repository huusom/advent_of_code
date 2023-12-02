module AdventOfCode.``2016``.``07``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let partition (input: string) =
    let a = input.Split [| '['; ']' |]

    let sn =
        [ for x in 0..2 .. a.Length - 1 -> a[x] ]
        |> String.concat "|"

    let hn =
        [ for x in 1..2 .. a.Length - 1 -> a[x] ]
        |> String.concat "|"

    sn, hn

let source = File.load 7 |> Seq.map partition |> Seq.cache

let abba input =
    input
    |> Seq.windowed 4
    |> Seq.exists (function
        | [| a; b; c; d |] -> a = d && b = c && a <> b
        | _ -> false)

let tls (sn, hn) = (abba sn) && not (abba hn)

let ssl (sn, hn: string) =
    sn
    |> Seq.windowed 3
    |> Seq.choose (function
        | [| a; c; b |] when a = b && a <> c -> Some(Text.toString [ c; a; c ])
        | _ -> None)
    |> Seq.exists hn.Contains

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.filter tls
        |> Seq.length
        |> should equal 105


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.filter ssl
        |> Seq.length
        |> should equal 258
