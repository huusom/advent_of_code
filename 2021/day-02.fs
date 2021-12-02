module AdventOfCode.``2021``.``02``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let parser =
    function
    | Rx "(forward) (\d+)" [ d; a ] -> (d, int a)
    | Rx "(down) (\d+)" [ d; a ] -> (d, int a)
    | Rx "(up) (\d+)" [ d; a ] -> (d, int a)
    | s -> failwithf "Huh: %s?" s

let source = File.loadWith parser 2

let navigate (x, y) =
    function
    | ("forward", a) -> (x + a, y)
    | ("down", a) -> (x, y + a)
    | ("up", a) -> (x, y - a)
    | s -> failwithf "Huh: '%A'?" s


let navigateWithAim (x, y, a) =
    function
    | ("forward", v) -> (x + v, y + v * a, a)
    | ("down", v) -> (x, y, a + v)
    | ("up", v) -> (x, y, a - v)
    | s -> failwithf "Huh: '%A'?" s


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.fold navigate (0, 0)
        |> fun (x, y) -> x * y
        |> should equal 1962940

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.fold navigateWithAim (0, 0, 0)
        |> fun (x, y, _) -> x * y
        |> should equal 1813664422
