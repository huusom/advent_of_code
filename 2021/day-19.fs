module AdventOfCode.``2021``.``19``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open FSharp.Collections.ParallelSeq

type Beacon = int * int * int

let inline add (x1, y1, z1) (x2, y2, z2) = (x1 + x2), (y1 + y2), (z1 + z2)
let inline sub (x1, y1, z1) (x2, y2, z2) = (x1 - x2), (y1 - y2), (z1 - z2)

let inline dist ((x1: int, y1: int, z1: int), (x2, y2, z2)) =
    abs (x1 - x2) + abs (y1 - y2) + abs (z1 - z2)

let rotationsOf =
    [ fun (x, y, z) -> (x, y, z)
      fun (x, y, z) -> (x, -y, -z)
      fun (x, y, z) -> (x, z, -y)
      fun (x, y, z) -> (x, -z, y)
      fun (x, y, z) -> (-x, y, -z)
      fun (x, y, z) -> (-x, -y, z)
      fun (x, y, z) -> (-x, z, y)
      fun (x, y, z) -> (-x, -z, -y)
      fun (x, y, z) -> (y, x, -z)
      fun (x, y, z) -> (y, -x, z)
      fun (x, y, z) -> (y, z, x)
      fun (x, y, z) -> (y, -z, -x)
      fun (x, y, z) -> (-y, x, z)
      fun (x, y, z) -> (-y, -x, -z)
      fun (x, y, z) -> (-y, z, -x)
      fun (x, y, z) -> (-y, -z, x)
      fun (x, y, z) -> (z, x, y)
      fun (x, y, z) -> (z, -x, -y)
      fun (x, y, z) -> (z, y, -x)
      fun (x, y, z) -> (z, -y, x)
      fun (x, y, z) -> (-z, x, -y)
      fun (x, y, z) -> (-z, -x, y)
      fun (x, y, z) -> (-z, y, x)
      fun (x, y, z) -> (-z, -y, -x) ]

type Scanner =
    { Beacons: Beacon list
      Rotations: Set<Beacon> list }

    static member Empty = { Beacons = []; Rotations = [] }

    static member Parse input =
        { Beacons = input
          Rotations = rotationsOf |> List.map (fun f -> List.map f input |> Set.ofList) }

let parse scanners line =
    match line with
    | Rx @"--- scanner \d+ ---" _ -> [] :: scanners
    | Rx @"(-?\d+),(-?\d+),(-?\d+)" [ Int x; Int y; Int z ] ->
        let hd :: tl = scanners
        ((x, y, z) :: hd) :: tl
    | _ -> scanners

let tryTranslate scanner (a, rotations) =
    let translate b =
        let t = sub a b
        let translated = rotations |> Set.map (add t)
        let c = (Set.intersect translated scanner).Count
        if (c >= 12) then Some(translated, t) else None

    rotations |> PSeq.map translate |> PSeq.tryFind Option.isSome |> Option.flatten


let tryOverlap (scannerA: Set<Beacon>) (scannerB: Scanner) =
    let mutable result = None

    Seq.allPairs scannerA scannerB.Rotations
    |> PSeq.map (tryTranslate scannerA)
    |> PSeq.tryFind Option.isSome
    |> Option.flatten

let align (scanners: Scanner list) =
    let aligned = System.Collections.Generic.Dictionary<int, (Set<Beacon> * Beacon)>()
    aligned[0] <- (scanners.Head.Rotations[0], (0, 0, 0))

    let remaining =
        System.Collections.Generic.HashSet<int>([ 0 .. scanners.Length - 1 ])

    while remaining.Count > 0 do
        try
            for i in remaining do
                for j in aligned.Keys do
                    match tryOverlap (fst aligned[j]) scanners[i] with
                    | Some(rotated, translation) ->
                        aligned[i] <- (rotated, translation)
                        remaining.Remove(i) |> ignore
                        failwith "bail"
                    | _ -> ()
        with _ ->
            ()

    aligned.Values |> List.ofSeq

let alignedOf input =
    input |> Seq.fold parse [] |> List.map Scanner.Parse |> align

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        File.load 19
        |> alignedOf
        |> List.map fst
        |> Seq.concat
        |> Seq.distinct
        |> Seq.length
        |> should equal 398



    [<Fact>]
    let ``puzzle 2 is correct`` () =
        File.load 19
        |> alignedOf
        |> PSeq.map snd
        |> fun l -> Seq.allPairs l l
        |> PSeq.map dist
        |> PSeq.max
        |> should equal 10965
