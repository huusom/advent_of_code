module AdventOfCode.``2018``.``02``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 02



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = "Not Yet!"

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let counts = 
            source
            |> Seq.map (Seq.countBy id >> Seq.map snd >> Set.ofSeq) 
            |> List.ofSeq

        let find n =
            counts |> Seq.filter (Set.contains n) |> Seq.length

        (find 2) * (find 3)            
        |> should equal 4920


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () = 
        let ids = 
            source
            |> Seq.map (Seq.map (id) >> List.ofSeq)
            |> List.ofSeq
            
        seq {
            for a in ids do 
                for b in ids do 
                    let zip = List.zip a b 
                    let s = List.sumBy (fun (a', b') -> if a' = b' then 0 else 1) zip 
                    if s = 1 then 
                        yield zip 
                            |> List.filter (fun x -> (fst x) = (snd x)) 
                            |> List.map fst 
                            |> Text.toString
        } 
        |> Seq.head 
        |> should equal "fonbwmjquwtapeyzikghtvdxl"


