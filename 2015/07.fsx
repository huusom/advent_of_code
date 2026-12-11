#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date 

open Regex

let data =
    [
        "123 -> x"
        "456 -> y"
        "x AND y -> d"
        "x OR y -> e"
        "x LSHIFT 2 -> f"
        "y RSHIFT 2 -> g"
        "NOT x -> h"
        "NOT y -> i"
    ]

let (|Wire|_|) memory key = Map.tryFind key memory

let parse memory line =
    match line with
    | Rx "^(\d+) -> (\w+)" [ v; t ] -> Map.add t (uint16 v) memory |> Some
    | Rx "^(\w+) -> (\w+)" [ Wire memory a; t ] -> Map.add t a memory |> Some
    | Rx "^(\d+) AND (\w+) -> (\w+)" [ a; Wire memory b; c ] -> Map.add c ((uint16 a) &&& b) memory |> Some
    | Rx "^(\w+) AND (\w+) -> (\w+)" [ Wire memory a; Wire memory b; c ] -> Map.add c (a &&& b) memory |> Some
    | Rx "^(\d+) OR (\w+) -> (\w+)" [ a; Wire memory b; c ] -> Map.add c ((uint16 a) ||| b) memory |> Some
    | Rx "^(\w+) OR (\w+) -> (\w+)" [ Wire memory a; Wire memory b; c ] -> Map.add c (a ||| b) memory |> Some
    | Rx "^(\w+) LSHIFT (\d+) -> (\w+)" [ Wire memory a; b; c ] -> Map.add c (a <<< (int b)) memory |> Some
    | Rx "^(\w+) RSHIFT (\d+) -> (\w+)" [ Wire memory a; b; c ] -> Map.add c (a >>> (int b)) memory |> Some
    | Rx "^NOT (\w+) -> (\w+)" [ Wire memory a; b ] -> Map.add b (~~~a) memory |> Some
    | _ -> None

let rec update memory i (lines: System.Collections.Generic.List<string>) =
    if lines.Count = 0 then
        memory
    else
        match parse memory lines.[i] with
        | None -> update memory (i + 1) lines
        | Some mem ->
            lines.RemoveAt i
            update mem 0 lines

// puzzle: 1
// answer: 3176us
let p1 = source |> System.Collections.Generic.List<string>
p1 |> update Map.empty 0 |> Map.find "a"
|> References.show date 1

// puzzle: 1
// answer: 14710us
let p2 = source |> System.Collections.Generic.List<string>
p2.[3] <- "3176 -> b"
p2 |> update Map.empty 0 |> Map.find "a"
|> References.show date 2