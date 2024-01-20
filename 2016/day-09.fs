module AdventOfCode.``2016``.``09``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 9|> Seq.head


let rec decompress (s: string) =
    match s.IndexOf '(' with
    | -1 -> s.Length
    | i ->
        let _, r =Text.splitAt i s 

        let j = r.IndexOf ')'

        let m =
            r.Substring(1, j - 1)
            |> Text.splitOn 'x'
            |> Array.map int

        i
        + m[0] * m[1]
        + decompress (r.Substring(j + 1 + m[0]))


let rec decompress' (s: string) =
    match s.IndexOf '(' with
    | -1 -> uint64 s.Length
    | i ->
        let _, r = Text.splitAt i s 

        let j = r.IndexOf ')'

        let m =
            r.Substring(1, j - 1)
            |> Text.splitOn 'x'
            |> Array.map int

        (uint64 i)
        + ((uint64 m[1])
           * decompress' (r.Substring(j + 1, m[0])))
        + decompress' (r.Substring(j + 1 + m[0]))


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        source |> decompress |> should equal 70186

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        source |> decompress' |> should equal 10915059201UL
