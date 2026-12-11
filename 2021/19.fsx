#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let (|Int|_|) (s: string) =
    match System.Int32.TryParse(s) with
    | true, v -> Some v
    | _ -> None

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

        if (c >= 12) then
            Some(translated, t)
        else
            None

    rotations |> Seq.map translate |> Seq.tryFind Option.isSome |> Option.flatten

let tryOverlap (scannerA: Set<Beacon>) (scannerB: Scanner) =
    Seq.allPairs scannerA scannerB.Rotations
    |> Seq.map (tryTranslate scannerA)
    |> Seq.tryFind Option.isSome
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
        with _ -> ()

    aligned.Values |> List.ofSeq

let alignedOf input =
    input |> Seq.fold parse [] |> List.map Scanner.Parse |> align

// 2021/19 [1]: 398
source
|> alignedOf
|> List.map fst
|> Seq.concat
|> Seq.distinct
|> Seq.length
|> References.show date 1

// 2021/19 [2]: 10965
source
|> alignedOf
|> Seq.map snd
|> fun l -> Seq.allPairs l l
|> Seq.map dist
|> Seq.max
|> References.show date 2
