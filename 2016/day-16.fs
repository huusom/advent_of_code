module AdventOfCode.``2016``.``16``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 16

let curve data =
    seq {
        yield! data
        yield '0'

        yield!
            data
            |> Seq.rev
            |> Seq.map (function
                | '0' -> '1'
                | _ -> '0')
    }

let rec fill size state =
    if Seq.length state < size then
        fill size (curve state)
    else
        Seq.take size state


let rec checksum data =
    let a =
        data
        |> Seq.chunkBySize 2
        |> Seq.map (function
            | [| a; b |] when a = b -> '1'
            | _ -> '0')

    if (Seq.length a) % 2 = 0 then checksum a else a

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () = 
        fill 272 "01111010110010011"
        |> checksum
        |> System.String.Concat
        |> should equal "00100111000101111"

    let ``puzzle 2 is correct`` () =
        fill 35651584 "01111010110010011"
        |> checksum
        |> System.String.Concat
        |> should equal "11101110011100110"
