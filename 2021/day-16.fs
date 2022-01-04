module AdventOfCode.``2021``.``16``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let decode =
    function
    | '0' -> [ 0; 0; 0; 0 ]
    | '1' -> [ 0; 0; 0; 1 ]
    | '2' -> [ 0; 0; 1; 0 ]
    | '3' -> [ 0; 0; 1; 1 ]
    | '4' -> [ 0; 1; 0; 0 ]
    | '5' -> [ 0; 1; 0; 1 ]
    | '6' -> [ 0; 1; 1; 0 ]
    | '7' -> [ 0; 1; 1; 1 ]
    | '8' -> [ 1; 0; 0; 0 ]
    | '9' -> [ 1; 0; 0; 1 ]
    | 'A' -> [ 1; 0; 1; 0 ]
    | 'B' -> [ 1; 0; 1; 1 ]
    | 'C' -> [ 1; 1; 0; 0 ]
    | 'D' -> [ 1; 1; 0; 1 ]
    | 'E' -> [ 1; 1; 1; 0 ]
    | 'F' -> [ 1; 1; 1; 1 ]


let source = File.text 16 |> Seq.collect decode |> Array.ofSeq

type Packet =
    | Literal of int64 * int64 * int64
    | Operator of int64 * int64 * Packet list

let to_int (input: int seq) =
    let l = Seq.length input - 1
    input |> Seq.mapi (fun i b -> (int64 b) * pown 2L (l - i)) |> Seq.sum


let parse_literal (input: int []) =
    let l =
        Seq.initInfinite (fun i -> input.[i * 5]) |> Seq.takeWhile ((=) 1) |> Seq.length

    let v =
        seq {
            for i in 0 .. l do
                yield! input.[i * 5 + 1..i * 5 + 4]
        }
        |> to_int

    v, input.[l * 5 + 5..]


let (|Lit|_|) (input: int []) =
    match to_int input.[3..5] with
    | 4L ->
        let v = to_int input.[0..2]
        Some(v, 4)
    | _ -> None

let (|Opl|_|) (input: int []) =
    match input.[6] with
    | 0 ->
        let v = to_int input.[0..2]
        let t = to_int input.[3..5]
        let l = to_int input.[7..21] |> int
        Some(v, t, l)
    | _ -> None

let (|Opc|_|) (input: int []) =
    match input.[6] with
    | 1 ->
        let v = to_int input.[0..2]
        let t = to_int input.[3..5]
        let l = to_int input.[7..17] |> int
        Some(v, t, l)
    | _ -> None


let rec parse input =
    match input with
    | [||] -> None
    | _ when input.Length < 10 -> None
    | Lit (v, t) ->
        let l, i = parse_literal input.[6..]
        Some(Literal(v, t, l), i)
    | Opl (v, t, l) ->
        let sp = Seq.unfold parse input.[22..21 + l] |> Seq.toList
        Some(Operator(v, t, sp), input.[22 + l..])
    | Opc (v, t, c) ->
        let sp, i =
            [ 1 .. c ] |> List.mapFold (fun i _ -> parse i |> Option.get) input.[18..]

        Some(Operator(v, t, sp), i)



let rec version =
    function
    | Literal (v, _, _) -> v
    | Operator (v, _, p) -> v + List.sumBy version p


let rec eval =
    function
    | Literal (_, _, v) -> v
    | Operator (_, 0L, p) -> p |> List.map eval |> List.sum
    | Operator (_, 1L, p) -> p |> List.map eval |> List.reduce (*)
    | Operator (_, 2L, p) -> p |> List.map eval |> List.min
    | Operator (_, 3L, p) -> p |> List.map eval |> List.max
    | Operator (_, 5L, [ p0; p1 ]) -> if (eval p0) > (eval p1) then 1L else 0L
    | Operator (_, 6L, [ p0; p1 ]) -> if (eval p0) < (eval p1) then 1L else 0L
    | Operator (_, 7L, [ p0; p1 ]) -> if (eval p0) = (eval p1) then 1L else 0L






type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Theory>]
    [<InlineData("D2FE28", 6L)>]
    [<InlineData("38006F45291200", 9L)>]
    [<InlineData("EE00D40C823060", 14L)>]
    [<InlineData("8A004A801A8002F478", 16L)>]
    [<InlineData("620080001611562C8802118E34", 12L)>]
    [<InlineData("C0015000016115A2E0802F182340", 23L)>]
    [<InlineData("A0016C880162017C3686B18A3D4780", 31L)>]
    let ``examples 1`` (packet, expected) =
        packet
        |> Seq.collect decode
        |> Array.ofSeq
        |> Array.unfold parse
        |> Seq.sumBy version
        |> should equal expected

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source |> Seq.unfold parse |> Seq.head |> version |> should equal 925L

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source |> Seq.unfold parse |> Seq.head |> eval |> should equal 342997120375L
