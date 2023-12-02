module AdventOfCode.``2016``.``20``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 20

let test =
    @"5-8
0-2
4-7"
    |> Text.splitOn '\n'

let parse (line: string) =
    let [| a; b |] = line.Split '-'
    (uint a), (uint b)


let pairsOf items =
    items |> Seq.map parse |> Seq.sortBy fst |> List.ofSeq


let rec collapse items  =
    function
    | [] -> items 
    | [x] -> x::items 
    | (a,b)::(c,d)::rst when (b + 1u) >= c -> collapse ((a,d)::items) rst
    | x::rst -> collapse (x::items) rst 

let rec reduce items = 
    let collapsed = collapse [] items 
    if collapsed.Length < items.Length 
    then collapsed |> List.sortBy fst |> reduce 
    else items 

let rec count max_value = 
    function 
    | [] -> 0u
    | [_,b]  -> max_value - b 
    | (_,b)::(c,d)::rst -> c - b + count max_value ((c,d)::rst)

test |> pairsOf |> reduce
source |> pairsOf |> reduce |> count System.UInt32.MaxValue




type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = ()
