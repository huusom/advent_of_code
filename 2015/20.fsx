#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date |> int 

open FSharp.Collections.ParallelSeq

let gifts10 house =
    seq {
        for elf in 1 .. house do
            if house % elf = 0 then yield elf * 10
    }
    |> Seq.sum

let gifts11 house =
    seq {
        for elf in 1 .. house do
            if house % elf = 0 && (house / elf) <= 50 then
                yield 11 * elf
    }
    |> Seq.sum


let tryFind gifts house = gifts house >= source

// puzzle: 1
// answer: 786240
seq { 786000 .. 787000 }
|> PSeq.tryFind (tryFind gifts10)
|> References.show date 1 

// puzzle: 2
// answer: 831600
seq { 831000 .. 832000 }
|> PSeq.tryFind (tryFind gifts11)
|> References.show date 2
