#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let md5 = System.Security.Cryptography.MD5.Create()
let doors = "UDLR" |> Seq.toArray

let is_door i =
    function
    | 'b'
    | 'c'
    | 'd'
    | 'e'
    | 'f' -> Some(doors[i])
    | _ -> None

let next (current: string) =
    current
    |> System.Text.Encoding.ASCII.GetBytes
    |> md5.ComputeHash
    |> Seq.map (fun x -> x.ToString("x2"))
    |> System.String.Concat
    |> Seq.take 4
    |> Seq.mapi is_door
    |> Seq.choose id

let move (x, y) =
    function
    | 'U' when y > 0 -> Some((x, y - 1), "U")
    | 'D' when y < 3 -> Some((x, y + 1), "D")
    | 'R' when x < 3 -> Some((x + 1, y), "R")
    | 'L' when x > 0 -> Some((x - 1, y), "L")
    | _ -> None

let navigate (coord, hash) =
    hash
    |> next
    |> Seq.choose (move coord)
    |> Seq.map (fun (p, x) -> (p, hash + x))

let bfs hash state eval =
    let start = 0, 0
    let q = System.Collections.Generic.PriorityQueue<(int * int) * string, int>()
    let mutable goal = state
    q.Enqueue((start, hash), hash.Length)

    while q.Count > 0 do
        for n in navigate (q.Dequeue()) do
            let ((x, y), h) = n

            if x = 3 && y = 3 then
                goal <- eval goal h
            else
                q.Enqueue(n, h.Length)

    goal

// 2016/17 [1]: RLDRUDRDDR
bfs source None (fun s h ->
    if Option.isNone s then
        Some(h.Substring(8))
    else
        s)
|> References.show date 1

// 2016/17 [2]: 498
bfs source 0 (fun s h -> max s (h.Length - 8)) |> References.show date 2
