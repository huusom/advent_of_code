#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

type Tokens =
    | LB
    | RB
    | D of int

let rec tokenize input =
    match input with
    | Rx @"^\[" _ -> LB :: tokenize (input.Substring 1)
    | Rx @"^(\d+)" [ d ] -> D(int d) :: tokenize (input.Substring d.Length)
    | Rx @"^\]" _ -> RB :: tokenize (input.Substring 1)
    | Rx @"^," _ -> tokenize (input.Substring 1)
    | _ -> []

let rec compare =
    function
    | [], [] -> true
    | [], _ -> true
    | _, [] -> false
    | hl :: left, hr :: right ->
        match hl, hr with
        | RB, RB
        | LB, LB -> compare (left, right)
        | D a, D b when a = b -> compare (left, right)
        | D a, D b when a < b -> true
        | D a, D b -> false
        | LB, D b -> compare (hl :: left, LB :: D b :: RB :: right)
        | D a, LB -> compare (LB :: D a :: RB :: left, hr :: right)
        | RB, D _ -> true
        | D _, RB -> false
        | LB, RB -> false
        | RB, LB -> true

// sanity: example
let ex =
    [ "[1,1,3,1,1]"
      "[1,1,5,1,1]"
      ""
      "[[1],[2,3,4]]"
      "[[1],4]"
      ""
      "[9]"
      "[[8,7,6]]"
      ""
      "[[4,4],4,4]"
      "[[4,4],4,4,4]"
      ""
      "[7,7,7,7]"
      "[7,7,7]"
      ""
      "[]"
      "[3]"
      ""
      "[[[]]]"
      "[[]]"
      ""
      "[1,[2,[3,[4,[5,6,7]]]],8,9]"
      "[1,[2,[3,[4,[5,6,0]]]],8,9]" ]

let exPairs =
    ex
    |> Seq.chunkBySize 3
    |> Seq.map (fun (a: string[]) -> tokenize a[0], tokenize a[1])

if
    exPairs
    |> Seq.mapi (fun i t -> i + 1, compare t)
    |> Seq.filter snd
    |> Seq.map fst
    |> Seq.sum
    <> 13
then
    failwith "example p1 wrong"

// 2022/13 [1]: 5882
source
|> Seq.chunkBySize 3
|> Seq.map (fun (a: string[]) -> tokenize a[0], tokenize a[1])
|> Seq.mapi (fun i t -> i + 1, compare t)
|> Seq.filter snd
|> Seq.map fst
|> Seq.sum
|> References.show date 1

// 2022/13 [2]: 24948
let comparer left right = if compare(left, right) then -1 else 1
let a = "[[2]]"
let b = "[[6]]"

let sorted =
    source
    |> Seq.filter (System.String.IsNullOrWhiteSpace >> not)
    |> Seq.append [ a; b ]
    |> Seq.map tokenize
    |> Seq.sortWith comparer
    |> Seq.toList

let i = 1 + List.findIndex ((=) (tokenize a)) sorted
let j = 1 + List.findIndex ((=) (tokenize b)) sorted
i * j |> References.show date 2
