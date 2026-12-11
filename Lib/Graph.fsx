module Graph

open System.Collections.Generic

type G<'a when 'a: equality> =
    { neighbors: 'a -> 'a list
      heuristic: 'a -> 'a -> int
      cost: 'a -> 'a -> int }

/// Breadth-first traversal from `start`. Returns a map of reachable
/// nodes to their distance in number of steps.
let bfsDistances (start: 'a) (neighbors: 'a -> 'a list) =
    let rec go frontier (dist: Map<'a, int>) steps =
        if List.isEmpty frontier then
            dist
        else
            let next =
                [ for p in frontier do
                    for q in neighbors p do
                        if not (Map.containsKey q dist) then yield q ]
                |> List.distinct

            let dist = List.fold (fun d p -> Map.add p steps d) dist next
            go next dist (steps + 1)

    go [ start ] (Map.add start 0 Map.empty) 1

/// All nodes reachable from `start`.
let reachable (start: 'a) (neighbors: 'a -> 'a list) =
    bfsDistances start neighbors |> Map.toSeq |> Seq.map fst |> Set.ofSeq

/// Shortest path (inclusive of both ends) by breadth-first search.
let bfsPath (start: 'a) goal (neighbors: 'a -> 'a list) =
    let rec reconstruct (came: Map<'a, 'a>) (p: 'a) (acc: 'a list) =
        if p = start then
            start :: acc
        else
            reconstruct came came.[p] (p :: acc)

    let rec go frontier (came: Map<'a, 'a>) =
        if List.exists (fun p -> p = goal) frontier then
            Some(reconstruct came goal [])
        else
            let next =
                [ for p in frontier do
                    for q in neighbors p -> (q, p) ]
                |> List.filter (fun (q, _) -> q <> start && not (Map.containsKey q came))
                |> List.distinctBy fst

            if List.isEmpty next then
                None
            else
                go
                    (List.map fst next)
                    (List.fold (fun m (q, p) -> Map.add q p m) came next)

    if start = goal then
        Some [ start ]
    else
        go [ start ] Map.empty

/// Dijkstra shortest distance from `start` to `goal`, or None.
let dijkstra start goal (g: G<'a>) =
    let pq = PriorityQueue<'a, int>()
    let dist = Dictionary<'a, int>()
    pq.Enqueue(start, 0)
    dist[start] <- 0

    let rec loop () =
        match pq.TryDequeue() with
        | (true, current, d) when d > dist[current] -> loop ()
        | (true, current, d) when current = goal -> Some d
        | (true, current, d) ->
            for n in g.neighbors current do
                let tentative = d + g.cost current n

                match dist.TryGetValue n with
                | (true, best) when best <= tentative -> ()
                | _ ->
                    dist[n] <- tentative
                    pq.Enqueue(n, tentative)

            loop ()
        | _ -> None

    loop ()

/// A* search. Returns Some path (start .. goal) inclusive, or None.
let search start goal (g: G<'a>) =
    let pq = System.Collections.Generic.PriorityQueue<'a, int>()
    let came = Dictionary<'a, 'a>()
    let gScore = Dictionary<'a, int>()

    pq.Enqueue(start, 0)
    gScore[start] <- 0
    let mutable found = false

    while pq.Count > 0 && not found do
        let current = pq.Dequeue()

        if current = goal then
            found <- true
        else
            for n in g.neighbors current do
                let tentative = gScore[current] + g.cost current n

                match gScore.TryGetValue n with
                | (true, best) when best <= tentative -> ()
                | _ ->
                    came[n] <- current
                    gScore[n] <- tentative
                    pq.Enqueue(n, tentative + g.heuristic n goal)

    if not found then
        None
    else
        let path = ResizeArray<'a>()
        let mutable cur = goal

        while cur <> start do
            path.Add cur
            cur <- came[cur]

        path.Add start
        path.Reverse()
        Some(path |> List.ofSeq)
