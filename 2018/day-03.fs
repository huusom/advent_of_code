module AdventOfCode.``2018``.``03``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 03

let (|Int|_|) input = match System.Int32.TryParse (input:string) with | true, i -> Some i | _ -> None

let parse =
    function 
    | Rx @"#(\d+) @ (\d+),(\d+): (\d+)x(\d+)" [Int i; Int x; Int y; Int w; Int h] -> i, [ for x' in x..(x+w-1) do for y' in y..(y+h-1) do x',y' ]
    | x -> huh x 

let claims = 
    source
    |> Seq.map parse 
    |> Map.ofSeq

let fold (dict : System.Collections.Generic.Dictionary<int * int, int list>) (i, coords )=
    for l in coords do 
        if dict.ContainsKey(l) 
        then dict[l] <- i :: dict[l]
        else dict.Add(l, [ i ])
    dict 

let canvas = 
    claims
    |> Map.toSeq
    |> Seq.fold fold (System.Collections.Generic.Dictionary<int * int, int list>())

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        canvas 
        |> Seq.sumBy (function KeyValue(_, [_]) -> 0 | _ -> 1) 
        |> should equal 113966

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        canvas
        |> Seq.choose (function KeyValue(_, [i]) -> Some(i) | _ -> None)
        |> Seq.countBy id 
        |> Seq.filter (fun (i,c) -> Map.find i claims |> List.length |> (=) c)
        |> Seq.head
        |> fst 
        |> should equal 235

