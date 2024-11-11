module AdventOfCode.``2016``.``22``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 22 |> Seq.skip 2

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

// create datacenter 
let center =
    source
    |> Seq.map parse 
    |> Map.ofSeq

// get size
let w, h = center.Keys |> Seq.fold (fun (x1, y1) (x2, y2) -> (max x1 x2), (max y1 y2)) (0,0)

// helper function to print the center and large nodes
let print big grid  = 

    let pretty loc = 
        match Map.find loc grid with 
        | _ when loc = (w,0) -> "G\u2009"
        | n when n.Used = 0 -> "_\u2009"
        | n when n.Used >= big -> "#\u2009"
        | _ -> ".\u2009"

    for y in [0..h] do 
        for x in [0..w] do 
            (x,y) |> pretty |> printf "%s"
        printfn ""

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () = 
        let mutable sum = 0

        for KeyValue(a, a') in center do 
            for KeyValue(b, b') in center do
                if a'.Used <> 0 && (a <> b) && b'.Avail > a'.Used then  
                    sum <- sum + 1
        sum |> should equal 987

    [<Fact>]
    let ``puzzle 2 is correct`` () = 
        // find biggest used value 
        let big = center |> Map.values |> Seq.map (fun n -> n.Used) |> Seq.distinct |> Seq.sort |> Seq.tail |> Seq.pairwise |> Seq.maxBy (fun (a,b) -> b/a) |> snd 

        // find the node with no used space
        let (x, y) = center |> Map.findKey (fun k  n -> n.Used = 0)

        // find the x coordinate of the leftmost node with big usage
        let wall_x = 
            center 
            |> Map.values 
            |> Seq.filter (fun n -> n.Used >= big )
            |> Seq.map (fun n -> Map.findKey (fun _ n' -> n' = n) center)
            |> Seq.minBy fst 
            |> fst 


        (x - (wall_x-1)) // move left pass the wall 
        |> (+) y // move up 
        |> (+) (w-1-1) // move right until just before G
        |> (+) ((w-1) * 5 ) // shuffle space and left until space is at 0,0
        |> (+) 1 // move G into place
        |> should equal 220 
        


