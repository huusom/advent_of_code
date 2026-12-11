#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

type Prog =
    { Memory: string []
      Runs: Set<int>
      Pointer: int
      Acc: int }

module Prog =
    let load input =
        { Memory = Array.ofSeq input
          Runs = Set.empty
          Pointer = 0
          Acc = 0 }

    let jmp n p = { p with Pointer = p.Pointer + n }
    let nop = jmp 1
    let acc n p = { p with Acc = p.Acc + n } |> jmp 1

    let exec p =
        match p.Memory[p.Pointer] with
        | Rx @"nop (.\d+)" [ _ ] -> nop p
        | Rx @"acc (.\d+)" [ n ] -> acc (int n) p
        | Rx @"jmp (.\d+)" [ n ] -> jmp (int n) p
        | x -> failwithf "WTF: %A" x

type Exec =
    | Interminable of Prog
    | Terminated of Prog
    | Valid of Prog

module Exec =
    let eval p =
        if Set.contains p.Pointer p.Runs then
            Interminable p
        elif p.Pointer >= p.Memory.Length then
            Terminated p
        else
            Valid { p with Runs = Set.add p.Pointer p.Runs }

    let rec run p =
        match eval p with
        | Valid p -> p |> Prog.exec |> run
        | x -> x

    let valueOf =
        function
        | Interminable p -> p.Acc
        | Terminated p -> p.Acc
        | Valid p -> p.Acc

    let mutate p =
        let insert n s =
            let c = Array.copy p.Memory
            c[n] <- s
            c

        let change n =
            match p.Memory[n] with
            | Rx @"nop (.\d+)" [ v ] ->
                Some { p with Memory = insert n (sprintf "jmp %s" v) }
            | Rx @"jmp (.\d+)" [ v ] ->
                Some { p with Memory = insert n (sprintf "nop %s" v) }
            | _ -> None

        seq { 0 .. (p.Memory.Length - 1) } |> Seq.choose change

    let isTerminated =
        function
        | Terminated _ -> true
        | _ -> false

// 2020/08 [1]: 1766
source |> Prog.load |> Exec.run |> Exec.valueOf |> References.show date 1

// 2020/08 [2]: 1639
source
|> Prog.load
|> Exec.mutate
|> Seq.skipWhile (Exec.run >> Exec.isTerminated >> not)
|> Seq.head
|> Exec.run
|> Exec.valueOf
|> References.show date 2
