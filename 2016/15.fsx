#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let parse = function
    | Rx @"Disc #(\d+) has (\d+) positions; at time=0, it is at position (\d+)." [ n; p; c ] ->
        (int n, int p, int c)
    | x -> References.unreachable x

let calc time (number, positions, current) =
    (number + current + time) % positions

let solve disks =
    let mutable time = 0

    while disks |> List.map (calc time) |> List.sum <> 0 do
        time <- time + 1

    time

let disks = source |> Seq.map parse |> Seq.toList

// 2016/15 [1]: 122318
disks |> solve |> References.show date 1

// 2016/15 [2]: 3208583
disks @ [ 7, 11, 0 ] |> solve |> References.show date 2
