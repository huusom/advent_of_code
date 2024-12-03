module AdventOfCode.``2021``.``19``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 19

type V = int[]
type B = System.Collections.Generic.List<V>

type Scanner =
    { Id: int
      Beacons: B
      DistMap: Map<int, V * V>
      DistSet: Set<int> }

let empty =
    { Id = 0
      Beacons = new B()
      DistMap = Map.empty
      DistSet = Set.empty }

let patternFail (x: 'a) = failwithf "Pattern Error: %A" x

let parse state =
    function
    | Rx @"--- scanner (\d+) ---" [ Int s ] -> { empty with Id = s } :: state
    | Rx @"(-?\d+),(-?\d+),(-?\d+)" [ Int x; Int y; Int z ] ->
        match state with
        | hd :: tl ->
            hd.Beacons.Add([| x; y; z |])
            hd :: tl
        | x -> patternFail x
    | "" -> state
    | x -> patternFail x

let combinations items =
    let l = List.length items - 1

    seq {
        for i in [ 0..l ] do
            for j in [ i + 1 .. l ] do
                yield items[i], items[j]
    }

let distance (a, b) =
    let d = Array.map2 (-) a b |> Array.sumBy (fun x -> x * x)
    d, (a, b)

let setDistance (s: Scanner) =
    let distMap =
        s.Beacons |> Seq.toList |> combinations |> Seq.map distance |> Map.ofSeq

    let distSet = distMap.Keys |> Set.ofSeq

    { s with
        DistMap = distMap
        DistSet = distSet }

let scanners = source |> Seq.fold parse [] |> List.map setDistance


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = Assert.Fail "Not solved yet!"

    [<Fact>]
    let ``puzzle 2 is correct`` () = Assert.Fail "Not solved yet!"
