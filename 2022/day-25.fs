module AdventOfCode.``2022``.``25``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 25

let powerOf = Array.init 22 (fun p -> System.Numerics.BigInteger.Pow(5, p))

let valueOf i c =
    let v =
        match c with
        | '=' -> -2
        | '-' -> -1
        | c -> (int c) - 48 
        |> bigint

    powerOf[i] * v

let snafu input = 
    input
    |> Seq.rev
    |> Seq.mapi valueOf
    |> Seq.sum 

let test =
    @"1=-0-2
12111
2=0=
21
2=01
111
20012
112
1=-1=
1-12
12
1=
122"
    |> Text.splitOn nl
    |> Array.map snafu 
    |> Array.sum 


let t = bigint 4890


let min' t n = [for x in  -2 .. 2 -> x,  ( t - (bigint x) * n) ] |> List.minBy (snd >> abs)

powerOf |> Array.minBy (min' t) |> (min' t)




let r = source |> Seq.map snafu |> Seq.sum 


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = ()

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = ()
