#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse (input: string seq) =
    let map =
        input
        |> Seq.skip 2
        |> Seq.map (fun (s: string) ->
            s.Split(" = (),".ToCharArray(), System.StringSplitOptions.RemoveEmptyEntries))
        |> Seq.choose (function
            | [| a; b; c |] -> Some(a, (b, c))
            | _ -> None)
        |> Map.ofSeq

    let arr = input |> Seq.head |> Seq.toArray
    arr, map

let next lookup rule token =
    Map.find token lookup
    |> match rule with
       | 'R' -> snd
       | _ -> fst

let solve (rules: char[], lookup) is_done start =
    let mutable count = 0
    let mutable current = start

    while not (is_done current) do
        let rule = rules[count % rules.Length]
        current <- next lookup rule current
        count <- count + 1

    count

let lcmOf numbers = List.reduce Arith.lcm64 numbers

// sanity: example p1
let ex1 =
    [ "RL"
      ""
      "AAA = (BBB, CCC)"; "BBB = (DDD, EEE)"; "CCC = (ZZZ, GGG)"
      "DDD = (DDD, DDD)"; "EEE = (EEE, EEE)"; "GGG = (GGG, GGG)"; "ZZZ = (ZZZ, ZZZ)" ]

if solve (parse ex1) ((=) "ZZZ") "AAA" <> 2 then
    failwith "example p1 wrong"

// 2023/08 [1]: 14257
let state = parse source
solve state ((=) "ZZZ") "AAA" |> References.show date 1

// sanity: example p2
let ex2 =
    [ "LR"
      ""
      "11A = (11B, XXX)"; "11B = (XXX, 11Z)"; "11Z = (11B, XXX)"
      "22A = (22B, XXX)"; "22B = (22C, 22C)"; "22C = (22Z, 22Z)"; "22Z = (22B, 22B)"
      "XXX = (XXX, XXX)" ]

if
    ex2
    |> parse
    |> snd
    |> Map.keys
    |> Seq.filter (Seq.last >> ((=) 'A'))
    |> Seq.map (fun k -> solve (parse ex2) (Seq.last >> ((=) 'Z')) k |> int64)
    |> List.ofSeq
    |> lcmOf
    <> 6L
then
    failwith "example p2 wrong"

// 2023/08 [2]: 16187743689077
state
|> snd
|> Map.keys
|> Seq.filter (Seq.last >> ((=) 'A'))
|> Seq.map (fun k -> solve state (Seq.last >> ((=) 'Z')) k |> int64)
|> List.ofSeq
|> lcmOf
|> References.show date 2
