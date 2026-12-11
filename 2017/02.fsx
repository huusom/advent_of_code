#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let parse ch = splitRemoveEmpty ch >> Array.map int

let source = File.linesFor date |> Seq.map (parse '\t') |> Seq.cache

let solve_1 input = Array.max input - Array.min input

let solve_2 (input: int array) =
    seq {
        let l = input.Length - 1

        for i in 0 .. l do
            let i' = input[i]

            for j in (i + 1) .. l do
                let j' = input[j]

                if i' % j' = 0 || j' % i' = 0 then
                    yield max i' j' / min i' j'
    }
    |> Seq.sum

// 2017/02 [1]: 37923
source |> Seq.sumBy solve_1 |> References.show date 1

// 2017/02 [2]: 263
source |> Seq.sumBy solve_2 |> References.show date 2
