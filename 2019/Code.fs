module AdventOfCode.``2019``.IntCode

#if INTERACTIVE
#load @"..\Lib\references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

open AdventOfCode.Lib
open Xunit
open FsUnit.Xunit

type ProgramOptions =
    { HaltOnWrite: bool
      Debug: string -> unit }
    static member Default = { HaltOnWrite = false; Debug = ignore }

type Progam<'a> =
    { mem: 'a array
      p: int
      input: 'a list
      output: 'a list
      Halt: bool
      Options: ProgramOptions }

let empty<'a> =
    { mem = Array.empty<'a>
      p = 0
      input = []
      output = []
      Halt = false
      Options = ProgramOptions.Default }

let load input =
    { empty<int> with mem = input |> Seq.toArray }

let parse input =
    input |> Text.splitOn ',' |> Seq.map int |> load

let get_output prg = prg.output

let set_input input prg = { prg with input = input }

let set_options options prg = { prg with Options = options }

let peek prg i =
    function
    | '0' -> Array.get prg.mem (prg.p + i) |> Array.get prg.mem
    | _ -> Array.get prg.mem (prg.p + i)

let add prg c b a =
    let c' = peek prg 1 c
    let b' = peek prg 2 b
    let a' = peek prg 3 '1'
    Array.set prg.mem a' (c' + b')
    { prg with p = prg.p + 4 }

let mul prg c b a =
    let c' = peek prg 1 c
    let b' = peek prg 2 b
    let a' = peek prg 3 '1'
    Array.set prg.mem a' (c' * b')
    { prg with p = prg.p + 4 }

let read prg c =
    let c' = peek prg 1 '1'
    let hd = List.head prg.input
    Array.set prg.mem c' hd
    { prg with input = List.tail prg.input; p = prg.p + 2 }

let write prg c =
    let c' = peek prg 1 c
    prg.Options.Debug(sprintf "output: %i" c')
    { prg with output = c' :: prg.output; p = prg.p + 2 }

let jze prg c b =
    let c' = peek prg 1 c
    let b' = peek prg 2 b
    { prg with p = if c' <> 0 then b' else prg.p + 3 }

let jnz prg c b =
    let c' = peek prg 1 c
    let b' = peek prg 2 b
    { prg with p = if c' = 0 then b' else prg.p + 3 }

let ls prg c b a =
    let c' = peek prg 1 c
    let b' = peek prg 2 b
    let a' = peek prg 3 '1'
    Array.set prg.mem a' (if c' < b' then 1 else 0)
    { prg with p = prg.p + 4 }

let eq prg c b a =
    let c' = peek prg 1 c
    let b' = peek prg 2 b
    let a' = peek prg 3 '1'
    Array.set prg.mem a' (if c' = b' then 1 else 0)
    { prg with p = prg.p + 4 }

let rec run prg =
    Array.get prg.mem prg.p
    |> sprintf "%05i"
    |> Seq.toList
    |> function
        | [ a; b; c; '0'; '1' ] -> add prg c b a |> run
        | [ a; b; c; '0'; '2' ] -> mul prg c b a |> run
        | [ _; _; c; '0'; '3' ] -> read prg c |> run
        | [ _; _; c; '0'; '4' ] when prg.Options.HaltOnWrite -> write prg c
        | [ _; _; c; '0'; '4' ] -> write prg c |> run
        | [ _; b; c; '0'; '5' ] -> jze prg c b |> run
        | [ _; b; c; '0'; '6' ] -> jnz prg c b |> run
        | [ a; b; c; '0'; '7' ] -> ls prg c b a |> run
        | [ a; b; c; '0'; '8' ] -> eq prg c b a |> run
        | [ _; _; _; '9'; '9' ] -> { prg with Halt = true }
        | h -> huh h

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    let prep day =
        File.text day
        |> parse
        |> set_options { ProgramOptions.Default with Debug = output.WriteLine }