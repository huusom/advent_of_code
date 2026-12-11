#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open FSharp.Collections.ParallelSeq
open Regex

let (|INT|_|) input =
    match System.Int32.TryParse(input: string) with
    | true, v -> Some v
    | _, _ -> None

let (|CHAR|_|) (input: string) = Some input[0]

let shift p l =
    match (p + l) % l with
    | i when i < 0 -> l + i
    | i -> i

let decode (code: char array) command =
    match command with
    | Rx @"swap position (\d+) with position (\d+)" [ INT x; INT y ] ->
        let c = code[x]
        code[x] <- code[y]
        code[y] <- c
        code

    | Rx "swap letter ([a-z]) with letter ([a-z])" [ CHAR x; CHAR y ] ->
        code
        |> Array.map (function
            | c when c = x -> y
            | c when c = y -> x
            | c -> c)

    | Rx @"reverse positions (\d+) through (\d+)" [ INT x; INT y ] ->
        seq {
            yield! code[0 .. (x - 1)]
            yield! Array.rev code[x .. y]
            yield! code[(y + 1) ..]
        }
        |> Array.ofSeq

    | Rx @"rotate left (\d+) step" [ INT x ] ->
        Array.init code.Length (fun i -> code[shift (i + x) code.Length])

    | Rx @"rotate right (\d+) step" [ INT x ] ->
        Array.init code.Length (fun i -> code[shift (i - x) code.Length])

    | Rx @"move position (\d+) to position (\d+)" [ INT x; INT y ] ->
        code
        |> Array.mapi (fun i c ->
            if i = y then code[x]
            elif i > y && i <= x then code[i - 1]
            elif i >= x && i < y then code[i + 1]
            else c)

    | Rx "rotate based on position of letter ([a-z])" [ CHAR x ] ->
        let i = Array.findIndex ((=) x) code
        let r = 1 + i + (if i >= 4 then 1 else 0)
        Array.init code.Length (fun i -> code[shift (i - r) code.Length])

    | _ -> code

// 2016/21 [1]: gcedfahb
Seq.fold decode ("abcdefgh".ToCharArray()) source
|> toString
|> References.show date 1

// 2016/21 [2]: hegbdcfa
let code = "fbgdceah".ToCharArray()
let predicate cipher = source |> Seq.fold decode cipher |> (=) code

code
|> List.ofArray
|> Arith.permutations
|> Seq.map Array.ofList
|> PSeq.find predicate
|> toString
|> References.show date 2
