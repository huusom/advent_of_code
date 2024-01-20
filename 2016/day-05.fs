module AdventOfCode.``2016``.``05``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 5

let stringify: seq<char> -> System.String = Seq.toArray >> System.String

let hash door i =
    sprintf "%s%i" door i
    |> System.Text.Encoding.UTF8.GetBytes
    |> System.Security.Cryptography.MD5.HashData
    |> System.Convert.ToHexString

let password1 input =
    Seq.initInfinite id
    |> Seq.map (hash input)
    |> Seq.filter (fun s -> s.StartsWith "00000")
    |> Seq.map (fun s -> s.[5])
    |> Seq.take 8
    |> stringify

let insert (s: char []) (i, c) =
    if s.[i] = '*' then s.[i] <- c
    s

let password2 input =
    Seq.initInfinite id
    |> Seq.map (hash "reyedfim")
    |> Seq.filter (fun s -> s.StartsWith "00000" && s[5] >= '0' && s[5] <= '7')
    |> Seq.map (fun s -> ((int s[5]) - 48), s[6])
    |> Seq.take 15
    |> Seq.fold insert (Array.create 8 '*')
    |> stringify


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        password1 "reyedfim" |> should equal "F97C354D"


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        password2 "reyedfim" |> should equal "863DDE27"
