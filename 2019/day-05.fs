module AdventOfCode.``2019``.``05``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.``2019``.IntCode
open AdventOfCode.Tools

let source = File.text 5

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let testFirst () =
        let prg = parse source

        let result = run { prg with input = [ 1 ] }
        result.output |> List.head |> should equal 9219874

    [<Fact>]
    let testSecond () =
        let prg = parse source

        let result = run { prg with input = [ 5 ] }
        result.output |> List.head |> should equal 5893654
