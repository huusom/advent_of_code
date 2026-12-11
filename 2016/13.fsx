#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date |> int

let is_wall n (x, y) =
    System.Convert.ToString(x * x + 3 * x + 2 * x * y + y + y * y + n, 2)
    |> Seq.sumBy int
    |> fun c -> c % 2 = 0

let is_bound (w, h) (x, y) = x >= 0 && x < w && y >= 0 && y < h

let neighboors num size (x, y) =
    [ x - 1, y; x + 1, y; x, y - 1; x, y + 1 ]
    |> List.filter (is_bound size)
    |> List.filter (is_wall num)

let cost =
    function
    | (1, 1) -> 0
    | _ -> 1

let breadth_first start neighboors cost =
    let visited = System.Collections.Generic.Dictionary<int * int, int>()
    let queue = System.Collections.Generic.Queue<int * int>()

    visited.Add(start, cost start)
    queue.Enqueue(start)

    while queue.Count > 0 do
        let current = queue.Dequeue()
        let value = visited[current]

        for next in neighboors current |> Seq.filter (visited.ContainsKey >> not) do
            visited.Add(next, value + (cost next))
            queue.Enqueue(next)

    visited

let start = 1, 1
let size = 50, 50

// 2016/13 [1]: 92
breadth_first start (neighboors source size) cost |> fun v -> v[31, 39]
|> References.show date 1

// 2016/13 [2]: 124
breadth_first start (neighboors source size) cost
|> Seq.filter (function
    | KeyValue(_, i) when i <= 50 -> true
    | _ -> false)
|> Seq.length
|> References.show date 2
