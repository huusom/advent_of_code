module AdventOfCode.Lib.Collections

module Tree =

    type Tree<'T> =
        | Node of Tree<'T> * Tree<'T>
        | Leaf of 'T
        override x.ToString() =
            match x with
            | Node (l, r) -> sprintf "[%O,%O]" l r
            | Leaf v -> sprintf "%O" v

    type Path<'T> =
        | Top
        | Left of Path<'T> * Tree<'T>
        | Right of Path<'T> * Tree<'T>
        override x.ToString() =
            match x with
            | Top -> "T"
            | Left (p, t) -> sprintf "L(%O,%O)" p t
            | Right (p, t) -> sprintf "R(%O,%O)" p t

    type Zipper<'T> =
        | Zip of Tree<'T> * Path<'T>
        override x.ToString() =
            let (Zip (t, p)) = x in sprintf "%O [%O]" t p

    /// Navigates to the left sub-tree
    let left =
        function
        | Zip (Leaf _, _) -> failwith "cannot go left"
        | Zip (Node (l, r), p) -> Zip(l, Left(p, r))

    /// Navigates to the right sub-tree
    let right =
        function
        | Zip (Leaf _, _) -> failwith "cannot go right"
        | Zip (Node (l, r), p) -> Zip(r, Right(p, l))

    /// Gets the value at the current position
    let current =
        function
        | Zip (Leaf x, _) -> x
        | _ -> failwith "cannot get current"

    // Navigate to the parent node
    let up =
        function
        | Zip (l, Left (p, r))
        | Zip (r, Right (p, l)) -> Zip(Node(l, r), p)
        | Zip (_, Top) -> failwith "cannot go up"

    // Navigate to the root of the tree
    let rec top =
        function
        | Zip (_, Top) as t -> t
        | tz -> top (up tz)

    // Create tree with one item
    let init v = Zip(Leaf v, Top)

    // insert at loc
    let insert (Zip (_, p)) t = Zip(t, p)

    let get (Zip (t, _)) = t

    let rec depth =
        function
        | Top -> 0
        | Left (p, _) -> 1 + depth p
        | Right (p, _) -> 1 + depth p

    let rec tryFind pred =
        function
        | z when pred z -> Some z
        | Zip (Leaf _, _) -> None
        | z ->
            match tryFind pred (left z) with
            | Some v -> Some v
            | None -> tryFind pred (right z)

module Grid =
    let size g =
        (Array2D.length2 g), (Array2D.length1 g)

    let row<'a> (g: 'a [,]) r = g[r, *]
    let col<'a> (g: 'a [,]) c = g[*, c]

    let inside g (x, y) =
        let w, h = size g
        x >= 0 && x < w && y >= 0 && y < h

    let init<'a> (w, h) (initializer: int -> int -> 'a) = Array2D.init h w initializer

    let neighbors g (x, y) =
        [ (x + 1, y)
          (x - 1, y)
          (x, y + 1)
          (x, y - 1) ]
        |> List.filter (inside g)

    let ofStrings: seq<string> -> char [,] = array2D

    let toString g =
        let _, h = size g

        [ for r in 0 .. (h - 1) -> row g r ]
        |> List.map System.String
        |> String.concat System.Environment.NewLine

    let coords g =
        let w, h = size g

        seq {
            for x in 0 .. (w - 1) do
                for y in 0 .. (h - 1) do
                    (x, y)
        }

    let get g (x, y) = Array2D.get g y x

    let set c g (x, y) =
        Array2D.set g y x c
        g

    let pretty (f: 'a -> string)  g = 
        let s = System.Text.StringBuilder() 
        let w, h = size g 

        for y in [0..(h-1)] do 
            for x in [0..(w-1)] do 
                get g (x,y) |> f |> s.Append |> ignore
            s.AppendLine() |> ignore

        s.ToString()

    let find g v =
        g |> coords |> Seq.find ((get g) >> (=) v)

    let astarSearch g eval start goal =
        let heuristic (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

        let frontier = System.Collections.Generic.PriorityQueue<int * int, int>()
        let from = System.Collections.Generic.Dictionary<int * int, int * int>()
        let cost = System.Collections.Generic.Dictionary<int * int, int>()

        frontier.Enqueue(start, 0)
        from[start] <- start
        cost[start] <- 0

        while frontier.Count > 0 && frontier.Peek() <> goal do
            let current = frontier.Dequeue()

            for n in neighbors g current do
                match eval g current n with
                | None -> ()
                | Some c ->
                    let nc = c + cost[current]

                    if not (cost.ContainsKey n) || nc < cost[n] then
                        cost[n] <- nc
                        let p = nc + (heuristic n goal)
                        frontier.Enqueue(n, p)
                        from[n] <- current

        if (from.ContainsKey goal) then
            Seq.unfold (fun p -> let n = from[p] in if p = n then None else Some(n, n)) goal
            |> Seq.rev
            |> Seq.toList
            |> Some
        else
            None

    let djikstraSeach g eval start goal =
        let frontier = System.Collections.Generic.PriorityQueue<int * int, int>()
        let from = System.Collections.Generic.Dictionary<int * int, int * int>()
        let cost = System.Collections.Generic.Dictionary<int * int, int>()

        frontier.Enqueue(start, 0)
        from[start] <- start
        cost[start] <- 0

        while frontier.Count > 0 && frontier.Peek() <> goal do
            let current = frontier.Dequeue()

            for n in neighbors g current do
                match eval g current n with
                | None -> ()
                | Some c ->
                    let nc = c + cost[current]

                    if not (cost.ContainsKey n) || nc < cost[n] then
                        cost[n] <- nc
                        let p = nc
                        frontier.Enqueue(n, p)
                        from[n] <- current

        if (from.ContainsKey goal) then
            Seq.unfold (fun p -> let n = from[p] in if p = n then None else Some(n, n)) goal
            |> Seq.rev
            |> Seq.toList
            |> Some
        else
            None

module SparseGrid =
    type T = System.Collections.Generic.Dictionary<(int * int), char>

    let ofSeq input =
        let grid = T()

        for k, v in input do
            grid[k] <- v

        grid

    let toString (grid: T) (x, y) (w, h) =
        let sb = System.Text.StringBuilder()

        for y' in y .. (h + y) do
            for x' in x .. (w + x) do
                if grid.ContainsKey(x', y') then
                    sb.Append(grid[x', y'])
                else
                    sb.Append '.'
                |> ignore

            sb.AppendLine() |> ignore

        sb.ToString()


module Graph = 
    open System.Collections.Generic
    type G<'l> = {
        neighbors : 'l -> 'l list 
        heuristic : 'l -> 'l -> int 
        cost: 'l -> 'l -> int 
    }

    let search<'l when 'l : equality>  start goal graph = 
        let queue = PriorityQueue<'l, int>()
        let costs = Dictionary<'l, int>() // cost from start to each position
        let from = Dictionary<'l, 'l>() // to reconstruct path
        costs[start] <- 0 
        queue.Enqueue(start, graph.heuristic start goal)
        while queue.Count > 0 && queue.Peek() <> goal do 
            let current = queue.Dequeue() 
            for neighbor in graph.neighbors current do 
                let movement = graph.cost current neighbor 
                let tentative = costs[current] + movement 
                match costs.TryGetValue neighbor with 
                | true, currentCost when tentative >= currentCost -> () 
                | _ -> 
                    costs[neighbor] <- tentative
                    from[neighbor] <- current
                    queue.Enqueue(neighbor, tentative + graph.heuristic neighbor goal)

        let rec reconstruct pos path =
            match from.TryGetValue pos with
            | true, parent -> reconstruct parent (pos :: path)
            | _ -> pos :: path

        if queue.Count = 0 
        then None 
        else reconstruct goal [] |> Some
        
    let dijkstra cost grid = {
        neighbors = Grid.neighbors grid 
        heuristic = fun _ _ -> 0
        cost = fun c n -> cost (grid[fst c, snd c]) (grid[fst n, snd n])
    }

    let astar cost grid = {
        neighbors = Grid.neighbors grid 
        heuristic = fun a b -> abs (fst a - fst b) + abs (snd a - snd b)
        cost = fun c n -> cost (grid[fst c, snd c]) (grid[fst n, snd n])
    }
