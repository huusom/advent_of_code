module AdventOfCode.``2016``.``25``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open FSharp.Collections.ParallelSeq

let source = File.load 25

type Program = {
    code : string array array 
    mutable p : int 
    mem : int array 
    mutable console : int list  // add an console to remember output in
}

let load input = {
    code = input |> Seq.map (Text.splitOnRemoveEmpty ' ') |> Array.ofSeq
    p = 0 
    mem = [|0;0;0;0|]
    console = []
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
    | [| "out"; x |] ->
        prog.console <- (get x) :: prog.console // add output to console
        1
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

// create a helper function to run the program until we have 8 bits of response
let start  x = 
    let prog = load source
    prog.mem[0] <- x
    prog |> run (fun _ p -> p.console.Length = 8) |> ignore
    prog.console 


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        // guestimate an upper limit and parallize it 
        [0..500]
        |> PSeq.find (fun x -> start x = [1; 0; 1; 0; 1; 0; 1; 0])
        |> should equal 196
