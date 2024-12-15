module AdventOfCode.``2024``.``11``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
let source = File.text 11

let split stone =
    match stone with
    | 0L -> [ 1L ]
    | even when ((log10 (float even)) + 1. |> int64) % 2L = 0 ->
        let s = even.ToString()
        [ s.Substring(0, s.Length / 2); s.Substring(s.Length / 2) ] |> List.map int64
    | _ -> [ 2024L * stone]

let blink stones = 
    let s = List.collect split stones
    Some(s.Length, s)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = 
        File.text 11    
        |> Text.splitOn ' '
        |> List.ofArray
        |> List.map int64 
        |> Seq.unfold blink 
        |> Seq.take 25
        |> Seq.last
        |> should equal 213625

    [<Fact>]
    let ``puzzle 2 is correct`` () = Assert.Fail "Not solved yet!"
