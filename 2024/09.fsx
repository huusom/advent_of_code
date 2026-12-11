#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let mapFolder id =
    function
    | 0, n -> Seq.init n (fun _ -> Some id), id
    | _, n -> Seq.init n (fun _ -> None), (id + 1L)

let parse (input: string) =
    input
    |> Seq.mapi (fun i c -> i % 2, int c - 48)
    |> Seq.mapFold mapFolder 0L
    |> fst
    |> Seq.concat
    |> Array.ofSeq

type Span = int * int64 option
type Disk = System.Collections.Generic.List<Span>

let partion (spans: int64 option list list) (block: int64 option): int64 option list list =
    match spans with
    | [] -> [ [ block ] ]
    | span :: rest when block = List.head span -> (block :: span) :: rest
    | _ -> [ block ] :: spans

let createSpan items =
    match items with
    | Some i :: _ -> List.length items, Some i
    | _ -> List.length items, None

let createDisk input =
    input |> Seq.fold partion [] |> Seq.map createSpan |> Seq.rev |> Disk

let findFile (disk: Disk) id = disk.FindIndex(snd >> Option.exists ((=) id))

let findSpace (disk: Disk) length =
    disk.FindIndex(fun span ->
        match span with
        | l, None -> l >= length
        | _ -> false)

// sanity: example
let ex = "2333133121414131402"

let exBlocks = ex |> parse

let solve1 (blocks: int64 option array) =
    let blocks = Array.copy blocks
    let mutable f = System.Array.FindIndex(blocks, Option.isNone)
    let mutable e = System.Array.FindLastIndex(blocks, Option.isSome)

    while f < e do
        blocks[f] <- blocks[e]
        blocks[e] <- None
        f <- System.Array.FindIndex(blocks, f, Option.isNone)
        e <- System.Array.FindLastIndex(blocks, e, Option.isSome)

    blocks
    |> Seq.mapi (fun i ->
        function
        | None -> 0L
        | Some x -> int64 i * x)
    |> Seq.sum

let solve2 (input: string) =
    let disk = input |> parse |> createDisk

    let mutable id =
        disk.FindLast(snd >> Option.isSome)
        |> snd
        |> Option.defaultValue 0L

    while id >= 0L do
        let file = findFile disk id
        let space = findSpace disk (fst disk[file])

        if space > -1 && space < file then
            let fl = fst disk[file]
            let diff = fst disk[space] - fl
            disk[space] <- disk[file]
            disk[file] <- fl, None

            if diff > 0 then
                disk.Insert(space + 1, (diff, None))

        id <- id - 1L

    let collector (n, v) = seq { for _ in 1 .. n -> v }

    disk
    |> Seq.collect collector
    |> Seq.mapi (fun i ->
        function
        | None -> 0L
        | Some x -> int64 i * x)
    |> Seq.sum

if solve1 exBlocks <> 1928L then
    failwithf "example p1 = %d" (solve1 exBlocks)

if solve2 ex <> 2858L then
    failwithf "example p2 = %d" (solve2 ex)

// 2024/09 [1]: 6349606724455L
source |> parse |> solve1 |> References.show date 1

// 2024/09 [2]: 6376648986651L
solve2 source |> References.show date 2
