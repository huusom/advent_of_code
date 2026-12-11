#load @"../references.fsx"
#load "intcode.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let start a b =
    let prg = source |> IntCode.parse
    Array.set prg.mem 1 a
    Array.set prg.mem 2 b
    prg

let eval prg = (IntCode.run prg).mem[0]

// 2019/02 [1]: 3706713
start 12 2 |> eval |> References.show date 1

// 2019/02 [2]: 8609
let a, b =
    seq {
        for a in 0 .. 99 do
            for b in 0 .. 99 do
                (start a b |> eval), (a, b)
    }
    |> Seq.find (fst >> ((=) 19690720))
    |> snd

100 * a + b |> References.show date 2
