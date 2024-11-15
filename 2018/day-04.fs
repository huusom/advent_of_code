module AdventOfCode.``2018``.``04``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 04

let get_shifts (input: string seq) = 
    let dict = System.Collections.Generic.Dictionary<string, int array>() 

    let mutable current = "", 0 

    for l in (Seq.sort input) do 
        match l[19] with 
        | 'G' -> 
            current <- (l.Split(' ')[3]), (snd current)
        | 'f' -> 
            current <- (fst current), (l.Substring(15,2) |> int)
        | _ -> 
            let k, s = current
            let t = l.Substring(15,2) |> int 
            if not(dict.ContainsKey k) then 
                dict.Add(k, Array.create 60 0)
            for i in [s.. (t-1)] do
                dict[k][i] <- dict[k][i] + 1

    dict 
    |> Seq.map (function KeyValue(k,v) -> (k.Substring(1) |> int),v) 
    |> Seq.cache


let solve_by f guards = 
    let g,m = guards |> Seq.maxBy (snd >> f)
    let x = m |> Array.max |> fun i -> Array.findIndex ((=)i) m 
    g * x


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> get_shifts
        |> solve_by Array.sum
        |> should equal 140932


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> get_shifts
        |> solve_by Array.max
        |> should equal 51232

