module AdventOfCode.``2016``.``23``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 23

let test = 
    @"cpy 2 a
tgl a
tgl a
tgl a
cpy 1 a
dec a
dec a" 
    |> Text.splitOn nl 

type Program = {
    code : string array array 
    mutable p : int 
    mem : int array 
}

let load input = {
    code = input |> Seq.map (Text.splitOnRemoveEmpty ' ') |> Array.ofSeq
    p = 0 
    mem = [|0;0;0;0|]
}

let print prog = 
    for i in [0..(Array.length prog.code  - 1)] do 
        let concat = String.concat " " prog.code[i]
        if i = prog.p 
        then printfn "[%2i] * %-7s %A" i concat prog.mem
        else printfn "[%2i]   %s" i concat
    printfn "-------------"
    prog

let (|Int|_|) input = match System.Int32.TryParse (input:string) with true, i -> Some i | _ -> None 
let (|Reg|_|) = function | "a" -> Some 0 | "b" -> Some 1 | "c" -> Some 2 | "d" -> Some 3 | _ -> None

let exec prog = 
    let get =
        function 
        | Reg r -> prog.mem[r]
        | Int i -> i 
        | x -> huh x 
    let set x v = 
        match x with 
        | Reg r -> prog.mem[r] <- v 
        | x -> huh x 
    let move n = 
        prog.p <- prog.p + n

    match prog.code[prog.p] with
    |  [| "cpy"; x; y|] -> 
        x |> get |> set y 
        1
    | [| "tgl"; x |] -> 
        let p = prog.p + (get x)
        if p < prog.code.Length then 
            match prog.code[p] with 
            | [| "inc"; _  |] -> prog.code[p][0] <- "dec"
            | [| _; _ |] -> prog.code[p][0] <- "inc"
            | [| "jnz"; _; _ |] -> prog.code[p][0] <- "cpy"
            | [| _; _; _|] -> prog.code[p][0] <- "jnz"
            | x -> huh x 
        1
    | [| "inc"; Reg r |] -> 
        prog.mem[r] <- prog.mem[r] + 1
        1
    | [| "dec"; Reg r |] -> 
        prog.mem[r] <- prog.mem[r] - 1
        1
    | [| "jnz"; x; y |] -> 
        match get x with 
        | 0 -> 1
        | p -> (get y) 
    | x -> huh x      
    |> move 
    prog 

let run halt prog = 
    let mutable i = 0
    while not(halt i prog)  do 
        prog
        |> exec 
        |> ignore
    prog
    
#time 
let p = File.load 23 |> load 
p.mem[0] <- 12
let halt i prog =   prog.p >= prog.code.Length 
run halt p



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        let prog = 
            source
            |> load
        prog.mem[0] <- 7 // eggs
        prog 
            |> run (fun _ p -> p.p >= p.code.Length)
            |> ignore
        
        Array.get prog.mem 0 
        |> should equal 12800


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let prog = 
            source
            |> load
        prog.mem[0] <- 12 // eggs
        prog 
            |> run (fun _ p -> p.p >= p.code.Length)
            |> ignore
        
        Array.get prog.mem 0 
        |> should equal 479009360


