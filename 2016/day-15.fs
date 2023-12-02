module AdventOfCode.``2016``.``15``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 15

let calc time (number, positions, current) = (number + current + time) % positions

let solve disks =
    let mutable time = 0

    while disks |> List.map (calc time) |> List.sum |> (<>) 0 do
        time <- time + 1

    time

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        [ 1, 13, 11; 2, 5, 0; 3, 17, 11; 4, 3, 0; 5, 7, 2; 6, 19, 17 ]
        |> solve
        |> should equal 122318

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        [ 1, 13, 11; 2, 5, 0; 3, 17, 11; 4, 3, 0; 5, 7, 2; 6, 19, 17; 7, 11, 0 ]
        |> solve
        |> should equal 3208583
