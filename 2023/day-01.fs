module AdventOfCode.``2023``.``01``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open System.Text.RegularExpressions

let source = File.load 01

let solveWith lookup pattern input =
    let sum line =
        let a =
            Map.tryFind (Regex.Match(line, pattern).Value) lookup |> Option.defaultValue 0

        let b =
            Map.tryFind (Regex.Match(line, pattern, RegexOptions.RightToLeft).Value) lookup
            |> Option.defaultValue 0

        a * 10 + b

    input |> Seq.sumBy sum

let createLookup items lookup =
    items
    |> Seq.mapi (fun i n -> ((string) n), (i + 1))
    |> Seq.fold (fun m (k, v) -> Map.add k v m) lookup


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let lookup = createLookup [ 1..9 ] Map.empty

        let pattern = @"\d"

        source |> solveWith lookup pattern |> should equal 53974


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let numbers = Text.splitOn ' ' "one two three four five six seven eight nine"
        let lookup = Map.empty |> createLookup numbers |> createLookup [ 1..9 ]

        let pattern = numbers |> String.concat "|" |> (+) @"\d|"

        source |> solveWith lookup pattern |> should equal 52840
