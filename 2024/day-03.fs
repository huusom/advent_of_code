module AdventOfCode.``2024``.``03``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open System.Text.RegularExpressions

let rx_mul = Regex @"mul\((\d+),(\d+)\)|do\(\)|don't\(\)"

let multiply (m: Match) =
    if m.Value.StartsWith "mul" then
        (int m.Groups[1].Value) * (int m.Groups[2].Value)
    else
        0

let folder (enabled, sum) (m: Match) =
    match (enabled, m.Value) with
    | _, "don't()" -> false, sum
    | _, "do()" -> true, sum
    | true, _ -> true, (sum + multiply m)
    | _ -> enabled, sum

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        File.text 03 |> rx_mul.Matches |> Seq.sumBy multiply |> should equal 178538786

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        File.text 03
        |> rx_mul.Matches
        |> Seq.fold folder (true, 0)
        |> snd
        |> should equal 102467299
