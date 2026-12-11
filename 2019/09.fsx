#load @"../references.fsx"
#load "IntCode64.fs"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

open AdventOfCode.IntCode64

let run input =
    { Program.Empty with
        Memory = Program.load source
        Term = Term.createBufferTerm(Seq.singleton input) }
    |> Program.run

// self-test: program that outputs itself
let selftest =
    { Program.Empty with
        Memory =
            Program.load
                "109,1,204,-1,1001,100,1,100,1008,100,16,101,1006,101,0,99"
        Term = Term.createBufferTerm Seq.empty }
    |> Program.run

if selftest.Term.Output <> [ 109L; 1L; 204L; -1L; 1001L; 100L; 1L; 100L; 1008L; 100L; 16L; 101L; 1006L; 101L; 0L; 99L ] then
    failwith "day 9 self-test failed"

// 2019/09 [1]: 3063082071
run 1L |> (fun p -> p.Term.Output.Head) |> References.show date 1

// 2019/09 [2]: 81348
run 2L |> (fun p -> p.Term.Output.Head) |> References.show date 2
