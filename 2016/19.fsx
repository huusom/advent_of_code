#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date |> int

let puzzle_1 n =
    let elfs = System.Collections.Generic.Queue<int * int>()

    for i in 1 .. n do
        elfs.Enqueue(i, 1)

    while elfs.Count > 1 do
        match elfs.Dequeue() with
        | (_, 0) -> ()
        | (e, g) ->
            let (_, g') = elfs.Dequeue()
            elfs.Enqueue(e, g + g')

    elfs.Dequeue() |> fst

// largest power of 3 <= n; answer is n minus that
let puzzle_2 n =
    n - (System.Math.Log(float n) / System.Math.Log(3.) |> int |> pown 3)

// 2016/19 [1]: 1842613
source |> puzzle_1 |> References.show date 1

// 2016/19 [2]: 1424135
source |> puzzle_2 |> References.show date 2
