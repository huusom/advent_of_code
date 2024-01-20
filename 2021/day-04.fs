module AdventOfCode.``2021``.``04``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 4

let test =
    @"7,4,9,5,11,17,23,2,0,14,21,24,10,16,13,6,15,25,12,22,18,20,8,19,3,26,1

22 13 17 11  0
 8  2 23  4 24
21  9 14 16  7
 6 10  3 18  5
 1 12 20 15 19

 3 15  0  2 22
 9 18 13 17  5
19  8  7 25 23
20 11 10 24  4
14 21 16 12  6

14 21 17 24  4
10 16 15  9 19
18  8 23 26 20
22 11 13  6  5
 2  0 12  3  7"
    |> Text.splitOn nl

type pos = int * int
type board = pos list * Map<string, pos>

exception Found of int

let get_numbers source = Seq.head source |> Text.splitOn ','

let to_board input =
    ([]: (int * int) list),
    input
    |> Seq.mapi (fun y row -> row |> Seq.mapi (fun x n -> (Text.trim n), (x, y)))
    |> Seq.concat
    |> Map.ofSeq

let get_boards source =
    source
    |> Seq.tail
    |> Seq.chunkBySize 6
    |> Seq.map (
        Seq.tail
        >> Seq.map (fun (s: string) -> s.Split(" ", System.StringSplitOptions.RemoveEmptyEntries))
    )
    |> Seq.map to_board
    |> Seq.toList

let score number (_, map) =
    let n' = int number
    let b' = Map.keys map |> Seq.sumBy int
    n' * b'

let score_2 number (_, map) =
    let n' = int number
    let b' = Map.keys map |> Seq.sumBy int
    n' * (b' - n')

let check board =
    let lst = fst board

    let x =
        lst
        |> List.countBy fst
        |> List.exists (snd >> (=) 5)

    let y =
        lst
        |> List.countBy snd
        |> List.exists (snd >> (=) 5)

    x || y

let update number (board: board) =
    match Map.tryFind number (snd board) with
    | None -> board
    | Some p ->
        let b =
            ((p :: (fst board)), (Map.remove number (snd board)))

        if check b then
            b |> score number |> Found |> raise
        else
            b

let draw_number boards number = List.map (update number) boards

let calculate_1 boards numbers =
    try
        Seq.fold draw_number boards numbers |> ignore
        None
    with
    | Found n -> Some n

let update_2 number (board: board) =
    match Map.tryFind number (snd board) with
    | None -> Some board
    | Some p ->
        let b =
            ((p :: (fst board)), (Map.remove number (snd board)))

        if check b then None else Some b


let draw_number_2 boards number =
    match boards with
    | [ b ] ->
        match update_2 number b with
        | None -> (score_2 number b) |> Found |> raise
        | Some b' -> [ b' ]
    | _ -> List.choose (update_2 number) boards

let calculate_2 boards numbers =
    try
        Seq.fold draw_number_2 boards numbers |> ignore
        None
    with
    | Found n -> Some n

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``test 1`` () =
        let numbers = get_numbers test
        let boards = get_boards test

        calculate_1 boards numbers
        |> should equal (Some 4512)

    [<Fact>]
    let ``test 2`` () =
        let numbers = get_numbers test
        let boards = get_boards test

        calculate_2 boards numbers
        |> should equal (Some 1924)


    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let numbers = get_numbers source
        let boards = get_boards source

        calculate_1 boards numbers
        |> should equal (Some 38913)


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let numbers = get_numbers source
        let boards = get_boards source

        calculate_2 boards numbers
        |> should equal (Some 16836)
