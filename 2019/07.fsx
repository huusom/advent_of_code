#load @"../references.fsx"
#load "intcode.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

open IntCode

let run_amplifier prg i1 i0 =
    prg |> set_input [ i0; i1 ] |> run |> get_output |> List.head

let loop prg phases = Seq.fold (run_amplifier prg) 0 phases

let gen source phase =
    source
    |> parse
    |> set_input [ phase ]
    |> set_options { ProgramOptions.Default with HaltOnWrite = true }

let mapping phase amp =
    let n = { amp with input = amp.input @ [ phase ] } |> run

    if n.Halt then
        n, phase
    else
        let v = n.output |> List.head
        { n with output = [] }, v

let rec eval phase amplifiers =
    let a', p' = List.mapFold mapping phase amplifiers
    let e = List.last a'
    if e.Halt then p' else eval p' a'

// 2019/07 [1]: 844468
let prg = source |> parse

[ 0; 1; 2; 3; 4 ]
|> Arith.permutations
|> Seq.map (loop prg)
|> Seq.max
|> References.show date 1

// 2019/07 [2]: 4215746
[ 5; 6; 7; 8; 9 ]
|> Arith.permutations
|> Seq.map (fun lst -> List.map (gen source) lst |> eval 0)
|> Seq.max
|> References.show date 2
