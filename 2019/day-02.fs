module AdventOfCode.``2019``.``02``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools
open AdventOfCode.``2019``.IntCode

let source = File.text 2 

let start a b =
    let prg = source |> parse
    Array.set prg.mem 1 a
    Array.set prg.mem 2 b
    prg

let eval prg = (run prg).mem.[0]


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let first () =
        start 12 2 |> eval |> should equal 3706713

    [<Fact>]
    let second () =
        let a, b =
            seq {
                for a in 0 .. 99 do
                    for b in 0 .. 99 do
                        (start a b |> eval), (a, b)
            }
            |> Seq.find (fst >> (=) 19690720)
            |> snd

        100 * a + b |> should equal 8609
