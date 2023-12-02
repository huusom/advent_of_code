module AdventOfCode.``2023``.``01``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 01

let sumOf (sq: char seq) =
    let a = (sq |> Seq.head |> int) - 48
    let b = (sq |> Seq.last |> int) - 48
    a * 10 + b

let solveWith selector (input: string seq) =
    input |> Seq.map selector |> Seq.sumBy sumOf


let lookup =
    "one two three four five six seven eight nine".Split ' '
    |> Seq.mapi (fun v k -> k, (char (v + 49)))
    |> Map.ofSeq

let rx =
    lookup.Keys
    |> String.concat "|"
    |> sprintf "(\d|%s)"
    |> System.Text.RegularExpressions.Regex

let rec selector input =
    match rx.Match input with
    | m when not m.Success -> []
    | m when m.Value.Length = 1 -> m.Value[0] :: (selector (input.Substring(m.Index + m.Length)))
    | m ->
        (Map.find m.Value lookup)
        :: (selector (input.Substring(m.Index + m.Length - 2)))


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        solveWith (Seq.filter System.Char.IsDigit) source |> should equal 53974


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        solveWith selector source |> should equal 52840
