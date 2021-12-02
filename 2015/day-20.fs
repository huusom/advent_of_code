module AdventOfCode.``2015``.``20``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools
open FSharp.Collections.ParallelSeq

let gifts10 house =
    seq {
        for elf in 1 .. house do
            if house % elf = 0 then yield elf * 10
    }
    |> Seq.sum

let gifts11 house =
    seq {
        for elf in 1 .. house do
            if house % elf = 0 && (house / elf) <= 50 then
                yield 11 * elf
    }
    |> Seq.sum

let source = File.text 20 |> int

let tryFind gifts house = gifts house >= source


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        seq { 786000 .. 787000 }
        |> PSeq.tryFind (tryFind gifts10)
        |> should equal (Some 786240)

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        seq { 831000 .. 832000 }
        |> PSeq.tryFind (tryFind gifts11)
        |> should equal (Some 831600)
