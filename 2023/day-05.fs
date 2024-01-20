module AdventOfCode.``2023``.``05``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open System.Text.RegularExpressions
open FSharp.Collections.ParallelSeq

let source = File.load 05

let test =
    @"seeds: 79 14 55 13

seed-to-soil map:
50 98 2
52 50 48

soil-to-fertilizer map:
0 15 37
37 52 2
39 0 15

fertilizer-to-water map:
49 53 8
0 11 42
42 0 7
57 7 4

water-to-light map:
88 18 7
18 25 70

light-to-temperature map:
45 77 23
81 45 19
68 64 13

temperature-to-humidity map:
0 69 1
1 0 69

humidity-to-location map:
60 56 37
56 93 4"
    |> Text.splitOn nl


let parse lines =
    let to_map items =
        let categories =
            items |> List.last |> Text.select (Regex @"(\w+)-to-(\w+) map:") |> Seq.toArray

        let rules =
            items[.. (items.Length - 2)]
            |> List.map (Text.select (Regex @"(\d+)") >> Seq.map uint32 >> Seq.toArray)

        printfn "%A -> %A" items categories
        categories[0], (categories[1], rules)

    lines
    |> Seq.fold
        (fun lines line ->
            match lines with
            | [] -> [ [ line ] ]
            | _ when line = "" -> [] :: lines
            | hd :: tl -> (line :: hd) :: tl)

        []
    |> Seq.map to_map
    |> Map.ofSeq

let next num (dest, rules) =
    let lookup =
        function
        | [| d; s; l |] when num >= s && (num - s) <= (l - 1u) -> Some(d + (num - s))
        | _ -> None

    let v = rules |> List.tryPick lookup |> Option.defaultValue num
    dest, v

let rec find rules (source, num) =
    match Map.tryFind source rules with
    | None -> num
    | Some r ->
        let n = next num r
        find rules n


let input = source
let rules = input |> Seq.skip 2 |> parse
let seeds = input |> Seq.head |> Text.select (Regex "(\\d+)") |> Seq.map uint32

let solve_1 () =
    seeds
    |> Seq.map (fun s -> find rules ("seed", s))
    |> Seq.min

let solve_2 () =
    seq {
        for range in
            seeds
            |> Seq.chunkBySize 2 do
            let s = range[0]
            let e = range[0] + range[1]
            yield! seq { for i in s .. e do i }
    }
    |> PSeq.map (fun s -> find rules ("seed", s))
    |> PSeq.min










type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact>]
    let ``puzzle 2 is correct`` () = ()
