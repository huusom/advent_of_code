#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let to_int (c: char) = (int c) - 48

let solve_1 (input: string) =
    seq {
        yield! Seq.map to_int input
        yield to_int input[0]
    }
    |> Seq.pairwise
    |> Seq.filter (fun (a, b) -> a = b)
    |> Seq.sumBy fst

let solve_2 (input: string) =
    seq {
        let a = input |> Seq.map to_int |> Seq.toArray
        let l = input.Length
        let h = l / 2

        for i in 0 .. (l - 1) do
            if a[i] = a[(i + h) % l] then
                yield a[i]
    }
    |> Seq.sum

// 2017/01 [1]: 1228
source |> solve_1 |> References.show date 1

// 2017/01 [2]: 1238
source |> solve_2 |> References.show date 2
