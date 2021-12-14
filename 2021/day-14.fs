module AdventOfCode.``2021``.``14``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 14

let template input = input |> Seq.head

let rules input =
    input
    |> Seq.skip 2
    |> Seq.map
        (function
        | Rx "(\w)(\w) -> (\w)" [ a; b; c ] -> ((char a), (char b)), (char c)
        | x -> huh x)
    |> Map.ofSeq

let update k v =
    Map.change
        k
        (function
        | None -> Some v
        | Some n -> Some(n + v))

let insert rules (step, acc) (a, b) (n: int64) =
    let c = Map.find (a, b) rules

    let s' =
        step |> update (a, c) n |> update (c, b) n |> update (a, b) -n

    let a' = acc |> update c n
    s', a'

let expand rules (step, acc) = step |> Map.fold (insert rules) (step, acc)

let weights input =
    input |> Seq.countBy id |> Seq.map (fun (k, v) -> (k, (int64 v))) |> Map.ofSeq

let init input = input |> template |> Seq.pairwise |> weights

let acc input = input |> template |> weights

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let r = source |> rules
        let a = source |> acc
        let i = source |> init

        let v =
            [ 0 .. 9 ] |> Seq.fold (fun s _ -> expand r s) (i, a) |> snd |> Map.values

        Seq.max v - Seq.min v |> should equal 2703L


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let r = source |> rules
        let a = source |> acc
        let i = source |> init

        let v =
            [ 0 .. 39 ] |> Seq.fold (fun s _ -> expand r s) (i, a) |> snd |> Map.values

        Seq.max v - Seq.min v |> should equal 2984946368465L
