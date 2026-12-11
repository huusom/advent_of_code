#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date
let program = source |> Array.ofSeq

open Regex

let index =
    function
    | "a" -> 0
    | "b" -> 1
    | "c" -> 2
    | "d" -> 3
    | "p" -> 4
    | x -> References.unreachable x

let rec eval memory =
    let peek reg = Array.get memory (index reg)
    let poke reg = Array.set memory (index reg)
    let add reg v = (peek reg) + v |> poke reg
    let p = peek "p"

    if p >= program.Length then
        memory
    else
        match program[p] with
        | Rx @"cpy (-?\d+) ([a-d])" [ v; r ] ->
            poke r (int v)
            add "p" 1
        | Rx @"cpy ([a-d]) ([a-d])" [ v; r ] ->
            poke r (peek v)
            add "p" 1
        | Rx @"inc ([a-d])" [ r ] ->
            add r 1
            add "p" 1
        | Rx @"dec ([a-d])" [ r ] ->
            add r -1
            add "p" 1
        | Rx @"jnz (-?\d+) (-?\d+)" [ r; v ] ->
            if (int r) <> 0 then add "p" (int v) else add "p" 1
        | Rx @"jnz ([a-d]) (-?\d+)" [ r; v ] ->
            if (peek r) <> 0 then add "p" (int v) else add "p" 1
        | x -> References.unreachable x

        eval memory

let errata memory =
    Array.set memory 2 1
    memory

// 2016/12 [1]: 318117
Array.zeroCreate<int> 5
|> eval
|> Array.head
|> References.show date 1

// 2016/12 [2]: 9227771
Array.zeroCreate<int> 5
|> errata
|> eval
|> Array.head
|> References.show date 2
