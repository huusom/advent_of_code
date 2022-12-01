module AdventOfCode.``2022``.``01``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 1

let adder state =
    function
    | "" -> 0 :: state
    | n -> ((int n) + state.Head) :: (state.Tail)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.fold adder [ 0 ]
        |> List.max
        |> should equal 71502


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.fold adder [ 0 ]
        |> List.sortDescending
        |> List.take 3
        |> List.sum
        |> should equal 208191
