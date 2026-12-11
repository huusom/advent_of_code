#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let compare (lookup: Map<char, int>) (weight: string -> int) h1 h2 =
    let w1 = weight h1
    let w2 = weight h2

    match w1 - w2 with
    | 0 ->
        let c1, c2 =
            Seq.zip h1 h2
            |> Seq.skipWhile (fun (a, b) -> a = b)
            |> Seq.head

        lookup[c1] - lookup[c2]
    | i -> i

let solveWith cmp input =
    let map =
        input
        |> Seq.map (fun (line: string) -> line.Split ' ')
        |> Seq.map (fun a -> a[0], int a[1])
        |> Map.ofSeq

    map.Keys
    |> Seq.sortWith cmp
    |> Seq.mapi (fun i card -> (i + 1) * map[card])
    |> Seq.sum

let rank (lookupValue: string seq) =
    lookupValue
    |> Seq.rev
    |> Seq.mapi (fun i c -> c.Trim().[0], i)
    |> Map.ofSeq

let classify counts =
    match counts with
    | [ 5 ] -> 6
    | [ 4; 1 ] -> 5
    | [ 3; 2 ] -> 4
    | [ 3; 1; 1 ] -> 3
    | [ 2; 2; 1 ] -> 2
    | [ 2; 1; 1; 1 ] -> 1
    | _ -> 0

// part 1
let lookup1 = rank (seq [ "A"; "K"; "Q"; "J"; "T"; "9"; "8"; "7"; "6"; "5"; "4"; "3"; "2" ])

let weight1 (hand: string) =
    hand
    |> Seq.countBy id
    |> Seq.map snd
    |> Seq.sortDescending
    |> List.ofSeq
    |> classify

// part 2
let lookup2 = rank (seq [ "A"; "K"; "Q"; "T"; "9"; "8"; "7"; "6"; "5"; "4"; "3"; "2"; "J" ])

let weight2 (hand: string) =
    let newChar =
        hand
        |> Seq.filter ((<>) 'J')
        |> Seq.countBy id
        |> function
            | s when Seq.isEmpty s -> 'A'
            | s -> s |> Seq.maxBy snd |> fst

    hand.Replace('J', newChar)
    |> Seq.countBy id
    |> Seq.map snd
    |> Seq.sortDescending
    |> List.ofSeq
    |> classify

// sanity: example
let ex =
    [ "32T3K 765"
      "T55J5 684"
      "KK677 28"
      "KTJJT 220"
      "QQQJA 483" ]

if solveWith (compare lookup1 weight1) ex <> 6440 then
    failwith "example p1 wrong"

// 2023/07 [1]: 246163188
solveWith (compare lookup1 weight1) source |> References.show date 1

if solveWith (compare lookup2 weight2) ex <> 5905 then
    failwith "example p2 wrong"

// 2023/07 [2]: 245794069
solveWith (compare lookup2 weight2) source |> References.show date 2
