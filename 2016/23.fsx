#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

type Program =
    { code: string array array
      mutable p: int
      mem: int array }

let load input =
    { code = input |> Seq.map (splitRemoveEmpty ' ') |> Array.ofSeq
      p = 0
      mem = [| 0; 0; 0; 0 |] }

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
    | x -> References.unreachable x
    |> move

    prog

let run halt prog =
    let mutable i = 0

    while not (halt i prog) do
        prog |> exec |> ignore

    prog

// 2016/23 [1]: 12800
let prog1 = load source
prog1.mem[0] <- 7 // eggs
run (fun _ p -> p.p >= p.code.Length) prog1 |> ignore
prog1.mem[0] |> References.show date 1

// 2016/23 [2]: 479009360
let prog2 = load source
prog2.mem[0] <- 12 // eggs
run (fun _ p -> p.p >= p.code.Length) prog2 |> ignore
prog2.mem[0] |> References.show date 2
