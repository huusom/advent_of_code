#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open FSharp.Collections.ParallelSeq

type Program =
    { code: string array array
      mutable p: int
      mem: int array
      mutable console: int list }

let load input =
    { code = input |> Seq.map (splitRemoveEmpty ' ') |> Array.ofSeq
      p = 0
      mem = [| 0; 0; 0; 0 |]
      console = [] }

let (|Int|_|) input =
    match System.Int32.TryParse(input: string) with
    | true, i -> Some i
    | _ -> None

let (|Reg|_|) =
    function
    | "a" -> Some 0
    | "b" -> Some 1
    | "c" -> Some 2
    | "d" -> Some 3
    | _ -> None

let exec prog =
    let get =
        function
        | Reg r -> prog.mem[r]
        | Int i -> i
        | x -> References.unreachable x

    let set x v =
        match x with
        | Reg r -> prog.mem[r] <- v
        | x -> References.unreachable x

    let move n = prog.p <- prog.p + n

    match prog.code[prog.p] with
    | [| "cpy"; x; y |] ->
        x |> get |> set y
        1
    | [| "tgl"; x |] ->
        let p = prog.p + (get x)

        if p < prog.code.Length then
            match prog.code[p] with
            | [| "inc"; _ |] -> prog.code[p][0] <- "dec"
            | [| _; _ |] -> prog.code[p][0] <- "inc"
            | [| "jnz"; _; _ |] -> prog.code[p][0] <- "cpy"
            | [| _; _; _ |] -> prog.code[p][0] <- "jnz"
            | x -> References.unreachable x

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
        | p -> get y
    | [| "out"; x |] ->
        prog.console <- (get x) :: prog.console
        1
    | x -> References.unreachable x
    |> move

    prog

let run halt prog =
    let mutable i = 0

    while not (halt i prog) do
        prog |> exec |> ignore

    prog

// run the program until we have 8 bits of response
let start x =
    let prog = load source
    prog.mem[0] <- x
    prog |> run (fun _ p -> p.console.Length = 8) |> ignore
    prog.console

// 2016/25 [1]: 196
[ 0 .. 500 ]
|> PSeq.find (fun x -> start x = [ 1; 0; 1; 0; 1; 0; 1; 0 ])
|> References.show date 1
