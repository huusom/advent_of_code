#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let input = File.textFor date |> int

let manhattan (a, b) = abs a + abs b |> int

let ulam n =
    let k = ceil ((sqrt (float n) - 1.) / 2.)
    let d = (k + k + 1.) ** 2. - float n

    match d with
    | _ when d <= 2. * k + 1. -> k + 1. - d, -k
    | _ when d <= 4. * k + 1. -> -k, -3. * k - 1. + d
    | _ when d <= 6. * k + 1. -> -5. * k - 1. + d, k
    | _ -> k, 7. * k + 1. - d
    |> fun (x, y) -> int x, int y

type G = System.Collections.Generic.Dictionary<int * int, int>

let neighbors (g: G) (x, y) =
    [ (x - 1, y - 1)
      (x - 1, y + 0)
      (x - 1, y + 1)
      (x + 0, y - 1)
      (x + 0, y + 1)
      (x + 1, y - 1)
      (x + 1, y + 0)
      (x + 1, y + 1) ]
    |> List.filter g.ContainsKey
    |> List.sumBy (fun i -> g[i])

// 2017/03 [1]: 552
input - 1 |> ulam |> manhattan |> References.show date 1

// 2017/03 [2]: 330785
seq {
    let g = G()
    g.Add((0, 0), 1)

    for n in 1 .. 120 do
        let p = ulam n
        let v = neighbors g p
        g[p] <- v
        yield v
}
|> Seq.skipWhile (fun i -> i <= input)
|> Seq.head
|> References.show date 2
