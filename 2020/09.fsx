#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let pairs line =
    let l = Array.length line - 1
    let t = Array.get line l

    seq {
        for a in 0 .. l do
            for b in (a + 1) .. l do
                let a' = line[a]
                let b' = line[b]
                if a' + b' = t then yield true
    }
    |> Seq.exists id

let find size input =
    input
    |> Seq.map int
    |> Seq.windowed(size + 1)
    |> Seq.filter (pairs >> not)
    |> Seq.head
    |> Seq.last

exception Found of int list

let rec folder t current next =
    match List.sum current with
    | 0 -> [ next ]
    | i when i < t -> List.append current [ next ]
    | i when i > t -> folder t (List.tail current) next
    | t -> raise (Found current)

let search target input =
    try
        input |> Seq.map int |> Seq.fold (folder target) [] |> List.sum
    with
    | Found values ->
        let l = values |> List.sort
        (List.head l) + (List.last l)

// 2020/09 [1]: 14360655
find 25 source |> References.show date 1

// 2020/09 [2]: 1962331
search 14360655 source |> References.show date 2
