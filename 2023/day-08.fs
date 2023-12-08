module AdventOfCode.``2023``.``08``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"..\Lib\references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 08




let parse (input: string seq) =

    let map =
        input
        |> Seq.skip 2
        |> Seq.map (fun s -> s.Split(" = (),".ToCharArray(), System.StringSplitOptions.RemoveEmptyEntries))
        |> Seq.choose (function
            | [| a; b; c |] -> Some(a, (b, c))
            | _ -> None)
        |> Map.ofSeq

    let arr = input |> Seq.head |> Seq.toArray
    arr, map

let next lookup rule token =
    Map.find token lookup
    |> match rule with
       | 'R' -> snd
       | _ -> fst

let solve (rules, lookup) is_done start =
    let mutable count = 0
    let mutable current = start

    while not (is_done current) do
        let rule = Array.get rules (count % rules.Length)
        current <- next lookup rule current
        count <- count + 1

    count

let lcmOf numbers =
    let rec gcd a b = if b = 0L then a else gcd b (a % b)
    let lcm a b = (a * b) / gcd a b
    List.reduce lcm numbers

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let state = source |> parse
        solve state ((=) "ZZZ") "AAA" |> should equal 14257


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        let state = source |> parse

        state
        |> snd
        |> Map.keys
        |> Seq.filter (Seq.last >> ((=) 'A'))
        |> Seq.map (solve state (Seq.last >> ((=) 'Z')))
        |> Seq.map (int64)
        |> List.ofSeq
        |> lcmOf
        |> should equal 16187743689077L
