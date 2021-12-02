module AdventOfCode.``2015``.``23``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 23

type Inst =
    | HLF of string
    | TPL of string
    | INC of string
    | JMP of int
    | JIE of string * int
    | JIO of string * int


type Program = { a: uint; b: uint; p: int; memory: Inst array }
let empty = { a = 0u; b = 0u; p = 0; memory = [||] }

let create input =
    { empty with memory = input |> Seq.toArray }

let parse =
    function
    | Rx "jio (a|b), ([+-]\d+)" [ r; offset ] -> JIO(r, int offset)
    | Rx "inc (a|b)" [ r ] -> INC r
    | Rx "hlf (a|b)" [ r ] -> HLF r
    | Rx "tpl (a|b)" [ r ] -> TPL r
    | Rx "jmp ([+-]\d+)" [ offset ] -> JMP(int offset)
    | Rx "jie (a|b), ([+-]\d+)" [ r; offset ] -> JIE(r, int offset)
    | x -> failwithf "huh: %s" x

let rec eval prg =
    if prg.p >= prg.memory.Length || prg.p < 0 then
        prg
    else
        match prg.memory.[prg.p] with
        | INC "a" -> { prg with a = prg.a + 1u; p = prg.p + 1 }
        | INC "b" -> { prg with b = prg.b + 1u; p = prg.p + 1 }
        | HLF "a" -> { prg with a = prg.a / 2u; p = prg.p + 1 }
        | HLF "b" -> { prg with b = prg.b / 2u; p = prg.p + 1 }
        | TPL "a" -> { prg with a = prg.a * 3u; p = prg.p + 1 }
        | TPL "b" -> { prg with b = prg.b * 3u; p = prg.p + 1 }
        | JMP offset -> { prg with p = prg.p + offset }
        | JIO ("a", offset) when prg.a = 1u -> { prg with p = prg.p + offset }
        | JIO ("b", offset) when prg.b = 1u -> { prg with p = prg.p + offset }
        | JIO _ -> { prg with p = prg.p + 1 }
        | JIE ("a", offset) when prg.a % 2u = 0u -> { prg with p = prg.p + offset }
        | JIE ("b", offset) when prg.b % 2u = 0u -> { prg with p = prg.p + offset }
        | JIE _ -> { prg with p = prg.p + 1 }
        | x -> failwithf "huh: %A" x
        |> eval


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let p =
            source |> Seq.map parse |> create |> eval

        p.b |> should equal 184u

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let p = source |> Seq.map parse |> create

        eval { p with a = 1u }
        |> fun p -> p.b
        |> should equal 231u
