#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let rec calc f (sums: int64 list) elements =
    match elements with
    | [] -> sums
    | hd :: tl -> calc f (List.collect (f hd) sums) tl

let filter f (items: int64 list) =
    calc f [ items[1] ] items[2 ..] |> List.contains items[0]

let parse (input: string seq) =
    input
    |> Seq.map (fun (s: string) ->
        s.Split([| ':'; ' ' |], System.StringSplitOptions.RemoveEmptyEntries))
    |> Seq.map (Array.map int64 >> List.ofArray)
    |> Seq.toList

// sanity: example
let ex =
    [ "190: 10 19"
      "3267: 81 40 27"
      "83: 17 5"
      "156: 15 6"
      "7290: 6 8 6 15"
      "161011: 16 10 13"
      "192: 17 8 14"
      "21037: 9 7 18 13"
      "292: 11 6 16 20" ]

let explode1 a b = [ a + b; a * b ]

let explode2 a b =
    [ a + b
      a * b
      int64 (sprintf "%i%i" b a) ]

if ex |> parse |> List.filter (filter explode1) |> List.sumBy List.head <> 3749L then
    failwith "example p1"

if ex |> parse |> List.filter (filter explode2) |> List.sumBy List.head <> 11387L then
    failwith "example p2"

let items = parse source

// 2024/07 [1]: 3245122495150L
items |> List.filter (filter explode1) |> List.sumBy List.head |> References.show date 1

// 2024/07 [2]: 105517128211543L
items |> List.filter (filter explode2) |> List.sumBy List.head |> References.show date 2
