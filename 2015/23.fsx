#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date


open Regex

type Inst =
    | HLF of string
    | TPL of string
    | INC of string
    | JMP of int
    | JIE of string * int
    | JIO of string * int


type Program =
    {
        a: uint
        b: uint
        p: int
        memory: Inst array
    }

let empty = { a = 0u; b = 0u; p = 0; memory = [||] }

let create input =
    { empty with
        memory = input |> Seq.toArray
    }

let parse =
    function
    | Rx "jio (a|b), ([+-]\d+)" [ r; offset ] -> JIO(r, int offset)
    | Rx "inc (a|b)" [ r ] -> INC r
    | Rx "hlf (a|b)" [ r ] -> HLF r
    | Rx "tpl (a|b)" [ r ] -> TPL r
    | Rx "jmp ([+-]\d+)" [ offset ] -> JMP(int offset)
    | Rx "jie (a|b), ([+-]\d+)" [ r; offset ] -> JIE(r, int offset)
    | x -> failwithf "unreachable: %s" x

let rec eval prg =
    if prg.p >= prg.memory.Length || prg.p < 0 then
        prg
    else
        match prg.memory.[prg.p] with
        | INC "a" ->
            { prg with
                a = prg.a + 1u
                p = prg.p + 1
            }
        | INC "b" ->
            { prg with
                b = prg.b + 1u
                p = prg.p + 1
            }
        | HLF "a" ->
            { prg with
                a = prg.a / 2u
                p = prg.p + 1
            }
        | HLF "b" ->
            { prg with
                b = prg.b / 2u
                p = prg.p + 1
            }
        | TPL "a" ->
            { prg with
                a = prg.a * 3u
                p = prg.p + 1
            }
        | TPL "b" ->
            { prg with
                b = prg.b * 3u
                p = prg.p + 1
            }
        | JMP offset -> { prg with p = prg.p + offset }
        | JIO("a", offset) when prg.a = 1u -> { prg with p = prg.p + offset }
        | JIO("b", offset) when prg.b = 1u -> { prg with p = prg.p + offset }
        | JIO _ -> { prg with p = prg.p + 1 }
        | JIE("a", offset) when prg.a % 2u = 0u -> { prg with p = prg.p + offset }
        | JIE("b", offset) when prg.b % 2u = 0u -> { prg with p = prg.p + offset }
        | JIE _ -> { prg with p = prg.p + 1 }
        | x -> failwithf "unreachable: %A" x
        |> eval


let p = source |> Seq.map parse |> create

// puzzle: 1
// answer: 184u
p
|> eval
|> fun p -> p.b
|> References.show date 1

// puzzle: 2
// answer: 231u
eval { p with a = 1u }
|> fun p -> p.b
|> References.show date 2
