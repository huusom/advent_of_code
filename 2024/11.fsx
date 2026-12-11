#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let split (stone: int64) =
    if stone = 0L then
        [ 1L ]
    else
        let s = stone.ToString()

        if s.Length % 2 = 0 then
            [ s.Substring(0, s.Length / 2); s.Substring(s.Length / 2) ]
            |> List.map int64
        else
            [ 2024L * stone ]

let solve blinks (stones: int64 list) =
    let memo = System.Collections.Generic.Dictionary<int64 * int, int64>()

    let rec count stone n =
        if n = 0 then
            1L
        else
            match memo.TryGetValue((stone, n)) with
            | true, v -> v
            | _ ->
                let v = split stone |> List.sumBy (fun s -> count s (n - 1))
                memo[(stone, n)] <- v
                v

    stones |> List.sumBy (fun s -> count s blinks)

// sanity: example
let ex = [ 125L; 17L ]

if solve 25 ex <> 55312L then
    failwithf "example p1 = %d" (solve 25 ex)

if solve 75 ex <> 65601038650482L then
    failwithf "example p2 = %d" (solve 75 ex)

let stones = source.Split ' ' |> Array.map int64 |> List.ofArray

// 2024/11 [1]: 213625
solve 25 stones |> References.show date 1

// 2024/11 [2]
solve 75 stones |> References.show date 2
