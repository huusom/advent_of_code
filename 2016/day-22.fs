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

let test = 
    @"/dev/grid/node-x0-y0   10T    8T     2T   80%
/dev/grid/node-x0-y1   11T    6T     5T   54%
/dev/grid/node-x0-y2   32T   28T     4T   87%
/dev/grid/node-x1-y0    9T    7T     2T   77%
/dev/grid/node-x1-y1    8T    0T     8T    0%
/dev/grid/node-x1-y2   11T    7T     4T   63%
/dev/grid/node-x2-y0   10T    6T     4T   60%
/dev/grid/node-x2-y1    9T    8T     1T   88%
/dev/grid/node-x2-y2    9T    6T     3T   66%"
    |> Text.splitOn nl 
 
let data = source

let grid = 
    data 
    |> Seq.map parse
    |> Map.ofSeq

let pretty_print grid (w,h) big = 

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

let big = grid |> Map.values |> Seq.map (fun n -> n.Used) |> Seq.distinct |> Seq.sort |> Seq.tail |> Seq.pairwise |> Seq.maxBy (fun (a,b) -> b/a) |> snd 
let w,h = grid.Keys |> Seq.fold (fun a b -> (max (fst a) (fst b)), (max (snd a) (snd b))) (0,0)
let (x, y)  = grid |> Map.findKey (fun k  n -> n.Used = 0)
let wall_x = 
    grid 
    |> Map.values 
    |> Seq.filter (fun n -> n.Used >= big )
    |> Seq.map (fun n -> Map.findKey (fun _ n' -> n' = n) grid)
    |> Seq.minBy fst 
    |> fst 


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
    let ``puzzle 2 is correct`` () = 
        (x - (wall_x-1)) // move left pass the wall 
        |> (+) y // move up 
        |> (+) (w-1-1) // move right until just before G
        |> (+) ((w-1) * 5 ) // shuffle space and left until space is at 0,0
        |> (+) 1 // move G into place
        |> should equal 220 
        


