#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let balls color game =
    System.Text.RegularExpressions.Regex.Matches(game, "(\d+) " + color)
    |> Seq.map (fun m -> int m.Groups[1].Value)
    |> List.ofSeq

let is_possible r g b game =
    let reds = balls "red" game |> Seq.forall (fun n -> n <= r)
    let greens = balls "green" game |> Seq.forall (fun n -> n <= g)
    let blues = balls "blue" game |> Seq.forall (fun n -> n <= b)

    reds && greens && blues

let game_id game =
    System.Text.RegularExpressions.Regex.Match(game, @"Game (\d+)").Groups[1].Value |> int

let powerOf game =
    let r = balls "red" game |> Seq.max
    let g = balls "green" game |> Seq.max
    let b = balls "blue" game |> Seq.max

    r * g * b

// sanity: example
let ex =
    [ "Game 1: 3 blue, 4 red; 1 red, 2 green, 6 blue; 2 green"
      "Game 2: 1 blue, 2 green; 3 green, 4 blue, 1 red; 1 green, 1 blue"
      "Game 3: 8 green, 6 blue, 20 red; 5 blue, 4 red, 13 green; 5 green, 1 red"
      "Game 4: 1 green, 3 red, 6 blue; 3 green, 6 red; 3 green, 15 blue, 14 red"
      "Game 5: 6 red, 1 blue, 3 green; 2 blue, 1 red, 2 green" ]

if ex |> Seq.filter (is_possible 12 13 14) |> Seq.sumBy game_id <> 8 then
    failwith "example p1 wrong"

// 2023/02 [1]: 2632
source |> Seq.filter (is_possible 12 13 14) |> Seq.sumBy game_id |> References.show date 1

// sanity: example p2
if ex |> Seq.sumBy powerOf <> 2286 then
    failwith "example p2 wrong"

// 2023/02 [2]: 69629
source |> Seq.sumBy powerOf |> References.show date 2
