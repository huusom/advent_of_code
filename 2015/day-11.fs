module AdventOfCode.``2015``.``11``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 11

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

 
    [<Fact(Skip = "I figured it out myself")>]
    let ``puzzle 1 is correct`` () =  ()
       

    [<Fact(Skip = "I figured it out myself")>]
    let ``puzzle 2 is correct`` () = ()

    