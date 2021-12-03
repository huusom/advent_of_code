module AdventOfCode.``2021``.``03``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source =
    File.load 3
    |> Seq.map (Seq.map (int >> (+) -48) >> Seq.toArray)
    |> Seq.cache

let bits source =
    let len = Seq.length source / 2

    source
    |> Seq.reduce (Array.map2 (+))
    |> Array.map (fun v -> if v >= len then 1 else 0)

let to_int bits =
    let l = Array.length bits - 1

    bits
    |> Array.mapi (fun i f -> f * (pown 2 (l - i)))
    |> Seq.sum

let flip = Array.map ((^^^) 1)

let filter m (arr: int array seq) i =
    match Seq.length arr with
    | 1 -> arr
    | l ->
        let s = arr |> Seq.sumBy (fun a -> a.[i])
        let f = if (l - s) > s then 0 else 1
        arr |> Seq.filter (fun a -> m a.[i] f)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let g = source |> bits |> to_int
        let e = source |> bits |> flip |> to_int
        g * e |> should equal 2261546

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let o =
            [ 0 .. 11 ]
            |> Seq.fold (filter (=)) source
            |> Seq.head
            |> to_int

        let c =
            [ 0 .. 11 ]
            |> Seq.fold (filter (<>)) source
            |> Seq.head
            |> to_int

        o * c |> should equal 6775520
