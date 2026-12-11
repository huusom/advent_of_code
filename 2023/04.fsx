#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse line =
    let rx = System.Text.RegularExpressions.Regex @"(\d+|\|)"
    let tokens = [ for m in rx.Matches line -> m.Groups[1].Value ]
    let i = List.findIndex ((=) "|") tokens

    let c = tokens[0] |> int
    let a = tokens[1 .. (i - 1)] |> List.map int
    let b = tokens[(i + 1) ..] |> List.map int

    c, a, b

let pointsOf (_, winning, numbers) =
    numbers
    |> List.filter (fun n -> List.contains n winning)
    |> List.length
    |> function
        | 0 -> 0
        | n -> pown 2 (n - 1)

let copiesOf (n, winning, numbers) =
    numbers
    |> List.filter (fun x -> List.contains x winning)
    |> List.length
    |> fun l -> List.init l ((+) n)

// sanity: example
let ex =
    [ "Card 1: 41 48 83 86 17 | 83 86  6 31 17  9 48 53"
      "Card 2: 13 32 20 16 61 | 61 30 68 82 17 32 24 19"
      "Card 3:  1 21 53 59 44 | 69 82 63 72 16 21 14  1"
      "Card 4: 41 92 73 84 69 | 59 84 76 51 58  5 54 83"
      "Card 5: 87 83 26 28 32 | 88 30 70 12 93 22 82 36"
      "Card 6: 31 18 13 56 72 | 74 77 10 23 35 67 36 11" ]

if ex |> List.map parse |> List.map pointsOf |> List.sum <> 13 then
    failwith "example p1 wrong"

// 2023/04 [1]: 27845
source |> Seq.map parse |> Seq.map pointsOf |> Seq.sum |> References.show date 1

let solve2 (input: string seq) =
    let length = Seq.length input
    let sums = Array.create length 1

    for current in input |> Seq.map parse do
        let card, _, _ = current

        current
        |> copiesOf
        |> List.filter (fun c -> c < length)
        |> List.iter (fun copy -> sums[copy] <- sums[copy] + sums[card - 1])

    sums |> Array.sum

if solve2 ex <> 30 then
    failwith "example p2 wrong"

// 2023/04 [2]: 9496801
solve2 source |> References.show date 2
