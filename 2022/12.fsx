#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let grid = Grid.ofStrings source

let valueOf (c: char) =
    match c with
    | 'E' -> int 'z'
    | 'S' -> int 'a'
    | c -> int c

// can we step from f to t?
let ok g f t = valueOf (Grid.get g t) - valueOf (Grid.get g f) <= 1

let bfs g starts goal =
    let rec loop frontier visited steps =
        if List.exists (fun p -> Grid.get g p = goal) frontier then
            Some steps
        else
            let next =
                [ for p in frontier do
                    for q in Grid.neighbors g p do
                        if ok g p q && not (Set.contains q visited) then yield q ]
                |> List.distinct

            if next.IsEmpty then
                None
            else
                loop next (Set.union visited (Set.ofList next)) (steps + 1)

    loop (List.ofSeq starts) (Set.ofSeq starts) 0

let startPositions (g: char Grid.Grid) = Grid.findAll g 'a'

// sanity: example
let ex =
    Grid.ofStrings
        [ "Sabqponm"
          "abcryxxl"
          "accszExk"
          "acctuvwj"
          "abdefghi" ]

if bfs ex [ Grid.find ex 'S' ] 'E' <> Some 31 then
    failwith "example p1 wrong"

if bfs ex (startPositions ex) 'E' <> Some 29 then
    failwith "example p2 wrong"

// 2022/12 [1]: 440
bfs grid [ Grid.find grid 'S' ] 'E' |> References.show date 1

// 2022/12 [2]: 439
bfs grid (startPositions grid) 'E' |> References.show date 2
