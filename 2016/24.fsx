#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

// create a 2d grid from input
let grid = Grid.ofStrings source

// create list of markers
let locations = [ 0 .. 7 ] |> List.map (string >> Seq.head)

// create a search graph
let graph: Graph.G<int * int> =
    { neighbors = Grid.neighbors grid >> List.filter (fun l -> Grid.get grid l <> '#')
      heuristic = Pos.manhattan
      cost = fun _ _ -> 1 }

// create a distance function that can memoize distances
let distance (memoize: System.Collections.Generic.Dictionary<char * char, int option>) start goal =
    if memoize.ContainsKey(start, goal) then memoize[(start, goal)]
    elif memoize.ContainsKey(goal, start) then memoize[goal, start]
    else
        let s = Grid.find grid start
        let g = Grid.find grid goal

        let dist =
            Graph.search s g graph |> Option.map (List.length >> fun l -> l - 1)

        memoize.Add((start, goal), dist)
        dist

type state = int * (char list)

type Solver =
    { halt: state -> bool
      next: char list -> char list
      distance: char -> char -> int option }

let solve solver =
    let q = System.Collections.Generic.PriorityQueue<state, int>()
    q.Enqueue((0, [ '0' ]), 0)

    while q.Count > 0 && q.Peek() |> solver.halt |> not do
        let c, chars = q.Dequeue()

        for n in solver.next chars do
            match solver.distance (chars.Head) n with
            | None -> ()
            | Some d ->
                let s = (c + d), n :: chars
                q.Enqueue(s, c + d)

    match q.TryPeek() with
    | (true, _, y) -> Some(y)
    | _ -> None

// 2016/24 [1]: 448
let memoize1 = System.Collections.Generic.Dictionary<char * char, int option>()

{ halt = snd >> List.length >> ((=) locations.Length)
  next = fun c -> List.except c locations
  distance = distance memoize1 }
|> solve
|> References.show date 1

// 2016/24 [2]: 672
let memoize2 = System.Collections.Generic.Dictionary<char * char, int option>()

{ halt = snd >> List.length >> ((=) (locations.Length + 1))
  next = (fun c ->
    match List.except c locations with
    | [] -> [ '0' ]
    | lst -> lst)
  distance = distance memoize2 }
|> solve
|> References.show date 2
