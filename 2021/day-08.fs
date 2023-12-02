module AdventOfCode.``2021``.``08``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 8

let pow = [| 1000; 100; 10; 1 |]

let decode (input: string) =
    // tokens
    let t =
        input.Split([| ' '; '|' |], System.StringSplitOptions.RemoveEmptyEntries)
        |> Array.map Set.ofSeq

    // pattern
    let p = Array.create 10 Set.empty<char>

    p.[1] <- t |> Seq.find (fun s -> s.Count = 2)
    p.[4] <- t |> Seq.find (fun s -> s.Count = 4)
    p.[7] <- t |> Seq.find (fun s -> s.Count = 3)
    p.[8] <- t |> Seq.find (fun s -> s.Count = 7)
    p.[9] <- t |> Seq.find (fun s -> s.Count = 6 && s.IsSupersetOf p.[4])
    p.[0] <- t |> Seq.find (fun s -> s.Count = 6 && s <> p.[9] && s.IsSupersetOf p.[1])
    p.[6] <- t |> Seq.find (fun s -> s.Count = 6 && s <> p.[9] && s <> p.[0])
    p.[3] <- t |> Seq.find (fun s -> s.Count = 5 && s.IsSupersetOf p.[1])
    p.[5] <- t |> Seq.find (fun s -> s.Count = 5 && s <> p.[3] && p.[6].IsSupersetOf s) //is_subset' 6 s)
    p.[2] <- t |> Seq.find (fun s -> s.Count = 5 && s <> p.[3] && s <> p.[5])

    t.[10..]
    |> Seq.map (fun s -> Array.findIndex ((=) s) p)
    |> Seq.mapi (fun i v -> v * pow.[i])
    |> Seq.reduce (+)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.map (Text.splitOn ' ')
        |> Seq.collect (fun a -> a.[11..])
        |> Seq.filter
            (fun s ->
                match s.Length with
                | 2
                | 4
                | 3
                | 7 -> true
                | _ -> false)
        |> Seq.length
        |> should equal 452


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = source |> Seq.map decode |> Seq.sum |> should equal 1096964
