module AdventOfCode.``2016``.``24``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open AdventOfCode.Lib.Collections

let source = File.load 24
let test = 
    @"###########
#0.1.....2#
#.#######.#
#4.......3#
###########"
    |> Text.splitOn nl 

// create a 2d grid from input
let grid = Grid.ofStrings source

// create list of markers
let locations = [ 0 .. 7] |> List.map (string >> Seq.head)

// create a search graph
let graph  : Graph.G<int * int> =  {
    neighbors = Grid.neighbors grid >> List.filter (fun l -> (Grid.get grid l) <> '#')
    heuristic = fun (x1, y1) (x2, y2) -> abs(x1 - x2) + abs(y1 - y2)
    cost = fun _ _ -> 1 
} 

// creata a distance funtion that can memoize distances
let distance (memoize:System.Collections.Generic.Dictionary<char * char, int option>) start goal = 
    if memoize.ContainsKey(start, goal) then memoize[(start,goal)]
    elif memoize.ContainsKey(goal, start) then memoize[goal,start]
    else 
        let s = Grid.find grid start 
        let g = Grid.find grid goal 

        let dist = 
            Graph.search s g graph 
            |> Option.map (List.length >> fun l -> l - 1)
        memoize.Add((start, goal), dist)
        dist 

type state = int * (char list)

type Solver = {
    halt : state -> bool 
    next : char list -> char list 
    distance : char -> char -> int option 
}

let solve solver  =
    let q = System.Collections.Generic.PriorityQueue<state, int>() 
    q.Enqueue((0, ['0']), 0)
    while q.Count > 0 && q.Peek() |> solver.halt |> not  do 
        let c, chars = q.Dequeue() 
        for n in solver.next chars do  //List.except chars locations do 
            match  solver.distance (chars.Head) n with // distance (chars.Head) n with 
            | None -> () 
            | Some d -> 
                let s = (c+d), n :: chars 
                q.Enqueue (s, c+d)
    match q.TryPeek() with 
    | true, _, y -> Some (y)
    | _ -> None 


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () = 
        let memoize = System.Collections.Generic.Dictionary<char * char, int option >()
        { 
            halt = snd >> List.length >> (=) locations.Length // stop when all locations has been visited
            next = fun c -> List.except c locations // look at all other locations than visited
            distance = distance memoize // calcuate the steps between to locations
        } 
        |> solve 
        |> should equal (Some 448)


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let memoize = System.Collections.Generic.Dictionary<char * char, int option >()
        { 
            halt = snd >> List.length >> (=) (locations.Length + 1) // add one more location
            next = fun c -> match List.except c locations with | [ ] -> [ '0' ] | lst -> lst  // add '0' as the final destination
            distance = distance memoize
        } 
        |> solve 
        |> should equal (Some 448)
    

