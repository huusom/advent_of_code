module AdventOfCode.``2016``.``04``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 4

let stringify: seq<char> -> System.String = Seq.toArray >> System.String


let sorted input =
    input
    |> Seq.countBy id
    |> Seq.filter (fst >> (<>) '-')
    |> Seq.sortBy fst
    |> Seq.sortByDescending snd
    |> Seq.map fst
    |> Seq.toArray
    |> System.String

let parse =
    function
    | Rx "([a-z-]+)(\d+)\[(.+)\]" [ a; b; c ] -> (a,(int b),c)
    | x -> huh x

let valid (a: string, _, c: string) = (sorted a).StartsWith c

let rot n =
    function
    | '-' -> ' '
    | c -> char ((((int c) - 97) + n) % 26 + 97)

let find x (a, b, _) = 
    let s = Seq.map (rot b) a |> stringify
    s.StartsWith (x : string)


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.map parse
        |> Seq.filter valid
        |> Seq.sumBy (fun (_, b,_) -> b)
        |> should equal 185371


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        source
        |> Seq.map parse
        |> Seq.find (find "northpole")
        |> fun (_, n,_) -> n
        |> should equal 984
    
