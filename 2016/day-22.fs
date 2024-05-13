module AdventOfCode.``2016``.``22``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 22

type Node = {
    Size: int
    Used : int 
    Avail : int 
}

let (|INT|_|) input =
    match System.Int32.TryParse(input: string) with
    | true, v -> Some v
    | _, _ -> None

let parse =
    function 
    | Rx "/dev/grid/node-x(\\d+)-y(\\d+)\\s+(\\d+)T\\s+(\\d+)T\\s+(\\d+)T\\s+\\d+%" [INT x; INT y; INT size; INT used; INT avail] -> (x,y),{ Size = size; Used = used; Avail = avail }
    | x -> huh x 



type Test(output: Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``puzzle 1 is correct`` () = 
        let center = 
            source
            |> Seq.skip 2
            |> Seq.map parse
            |> List.ofSeq

        seq {
        for a',a in center do 
            if a.Used <> 0 then 
                for b',b in center do 
                    if a' <> b' && b.Avail >= a.Used then 
                        yield a,b 
        }
        |> Seq.length
        |> should equal 987

    [<Fact>]
    let ``puzzle 2 is correct`` () = ()

