#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let toOrbit (s: string) =
    match s.IndexOf(')') with
    | -1 -> None
    | i -> Some(s.Substring(0, i), s.Substring(i + 1))

let directOrbits map planet =
    map |> Seq.tryFind (snd >> ((=) planet)) |> Option.map fst

let rec getOrbits map planet =
    match directOrbits map planet with
    | None -> []
    | Some "COM" -> [ "COM" ]
    | Some p -> p :: getOrbits map p

let first source =
    let map = source |> Seq.choose toOrbit

    map
    |> Seq.map snd
    |> Seq.distinct
    |> Seq.sumBy (getOrbits map >> List.length)

let commonOrbit a b =
    seq {
        for x in a do
            for y in b do
                if x = y then yield x
    }
    |> Seq.head

let indexOf m p = m |> Seq.indexed |> Seq.find (snd >> ((=) p)) |> fst

let second source =
    let map = source |> Seq.choose toOrbit
    let toYou = getOrbits map "YOU"
    let toSan = getOrbits map "SAN"
    let common = commonOrbit toYou toSan
    indexOf toYou common + indexOf toSan common

// 2019/06 [1]: 251208
first source |> References.show date 1

// 2019/06 [2]: 397
second source |> References.show date 2
