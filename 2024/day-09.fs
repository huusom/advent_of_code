module AdventOfCode.``2024``.``09``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let mapFolder id =
    function
    | 0, n -> Seq.init n (fun _ -> Some id), id
    | _, n -> Seq.init n (fun _ -> None), (id + 1L)

let parse input =
    (input: seq<char>)
    |> Seq.mapi (fun i c -> i % 2, (int c - 48))
    |> Seq.mapFold mapFolder 0
    |> fst
    |> Seq.concat
    |> Array.ofSeq


type Span = int * int64 option
type Disk = System.Collections.Generic.List<Span>

let partion spans block =
    match spans with
    | [] -> [ block ] :: []
    | span :: rest when block = List.head span -> (block :: span) :: rest
    | _ -> [ block ] :: spans


let createSpan items =
    match items with
    | Some i :: _ -> (List.length items), Some i
    | _ -> (List.length items), None

let createDisk input =
    input |> Seq.fold partion [] |> Seq.map createSpan |> Seq.rev |> Disk

let findFile (disk: Disk) id =
    disk.FindIndex(snd >> Option.exists ((=) id))

let findSpace (disk: Disk) length =
    disk.FindIndex(fun span ->
        match span with
        | (l, None) -> l >= length
        | _ -> false)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let blocks = File.text 09 |> parse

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
            | Some x -> (int64 i) * x)
        |> Seq.sum
        |> should equal 6349606724455L


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let disk = File.text 09 |> parse |> createDisk

        let mutable id =
            disk.FindLast(snd >> Option.isSome) |> snd |> Option.defaultValue 0L

        while id >= 0L do
            let file = findFile disk id
            let space = findSpace disk (fst disk[file])

            if space > -1 && space < file then
                let fl = fst disk[file]
                let diff = (fst disk[space]) - fl

                disk[space] <- disk[file]
                disk[file] <- fl, None

                if (diff > 0) then
                    disk.Insert(space + 1, (diff, None))

            id <- id - 1L

        let collector (n, v) = seq { for _ in 1..n -> v }

        disk
        |> Seq.collect collector
        |> Seq.mapi (fun i ->
            function
            | None -> 0L
            | Some x -> (int64 i) * x)
        |> Seq.sum
        |> should equal 6376648986651L
