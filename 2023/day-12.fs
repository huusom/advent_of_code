module AdventOfCode.``2023``.``12``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 12

source
|> Seq.map (Text.splitOnRemoveEmpty ' ' >> Array.head)
|> Seq.maxBy (Seq.sumBy (function | '?' -> 1 | _ -> 0))


"????????????????????".Length

pown 2 20




type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact()>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact()>]
    let ``puzzle 2 is correct`` () = ()

