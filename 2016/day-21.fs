module AdventOfCode.``2016``.``21``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open FSharp.Collections.ParallelSeq

let source = File.load 21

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

    // printfn "decode %A \"%s\"" code command

    match command with
    | Rx "swap position (\\d+) with position (\\d+)" [ INT x; INT y ] ->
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
    | Rx "reverse positions (\\d+) through (\\d+)" [ INT x; INT y ] ->
        seq {
            yield! code[0 .. (x - 1)]
            yield! Array.rev code[x..y]
            yield! code[(y + 1) ..]
        }
        |> Array.ofSeq
    | Rx "rotate left (\\d+) step" [ INT x ] -> Array.init code.Length (fun i -> code[shift (i + x) code.Length])
    | Rx "rotate right (\\d+) step" [ INT x ] -> Array.init code.Length (fun i -> code[shift (i - x) code.Length])
    | Rx "move position (\\d+) to position (\\d+)" [ INT x; INT y ] ->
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


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.fold decode ("abcdefgh".ToCharArray())
        |> should equal [| 'g'; 'c'; 'e'; 'd'; 'f'; 'a'; 'h'; 'b' |]


    [<Fact>]
    let ``puzzle 2 is correct`` () = 
        let code = "fbgdceah".ToCharArray()
        let predicate cipher = source |> Seq.fold decode cipher |> (=) code 
        code 
        |> List.ofArray
        |> Math.perms
        |> Seq.map Array.ofList 
        |> PSeq.find predicate 
        |> should equal [|'h'; 'e'; 'g'; 'b'; 'd'; 'c'; 'f'; 'a'|]
