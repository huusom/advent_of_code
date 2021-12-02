module AdventOfCode.``2015``.``25``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 25

let codegen (coord, code) =
    let next = (code * 252533L) % 33554393L

    match coord with
    | (1, c) -> (c + 1, 1), next
    | (r, c) -> (r - 1, c + 1), next

let rec find state coord =
    let next = codegen state

    if coord = (fst next) then
        snd next
    else
        find next coord

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        find ((1, 1), 20151125L) (3010, 3019)
        |> should equal 8997277L


    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () = ()
