#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open System.Text.RegularExpressions

let rx = Regex @"\d+|[+*()]"
let tokenize input = [ for m in rx.Matches input -> m.Value ]

let prec =
    function
    | "*"
    | "+" -> 1
    | _ -> -1

let prec' =
    function
    | "*" -> 1
    | "+" -> 2
    | _ -> -1

let pop_while p s =
    let rec pop ls =
        function
        | x :: xs when p x -> pop (x :: ls) xs
        | xs -> ls, xs

    pop [] s

let shunt_yard_1 (s, q) token =
    match token with
    | "(" -> "(" :: s, q
    | ")" ->
        match pop_while ((<>) "(") s with
        | a, ("(" :: b)
        | a, b -> b, a @ q
    | t when prec t < 0 -> s, t :: q
    | op ->
        let splitter op' = prec op <= prec op'
        let a, b = pop_while splitter s
        op :: b, a @ q

let shunt_yard_2 (s, q) token =
    match token with
    | "(" -> "(" :: s, q
    | ")" ->
        match pop_while ((<>) "(") s with
        | a, ("(" :: b)
        | a, b -> b, a @ q
    | t when prec' t < 0 -> s, t :: q
    | op ->
        let splitter op' = prec' op < prec' op'
        let a, b = pop_while splitter s
        op :: b, a @ q

let parse shunt tokens =
    tokens
    |> List.fold shunt ([], [])
    |> fun (stack, queue) -> (List.rev queue) @ stack

let reduce op =
    function
    | b :: a :: r -> op a b :: r
    | x -> failwithf "wtf: %A" x

let eval s =
    function
    | "+" -> reduce (+) s
    | "*" -> reduce (*) s
    | t -> int64 t :: s

let calc shunt = tokenize >> parse shunt >> List.fold eval [] >> List.head

// sanity: puzzle-statement samples
let samples_1 =
    [ "1 + 2 * 3 + 4 * 5 + 6", 71L
      "1 + (2 * 3) + (4 * (5 + 6))", 51L
      "2 * 3 + (4 * 5)", 26L
      "5 + (8 * 3 + 9 + 3 * 4 * 3)", 437L
      "5 * 9 * (7 * 3 * 3 + 9 * 3 + (8 + 6 * 4))", 12240L
      "((2 + 4 * 9) * (6 + 9 * 8 + 6) + 6) + 2 + 4 * 2", 13632L ]

let samples_2 =
    [ "1 + 2 * 3 + 4 * 5 + 6", 231L
      "1 + (2 * 3) + (4 * (5 + 6))", 51L
      "2 * 3 + (4 * 5)", 46L
      "5 + (8 * 3 + 9 + 3 * 4 * 3)", 1445L
      "5 * 9 * (7 * 3 * 3 + 9 * 3 + (8 + 6 * 4))", 669060L
      "((2 + 4 * 9) * (6 + 9 * 8 + 6) + 6) + 2 + 4 * 2", 23340L ]

for e, x in samples_1 do
    if calc shunt_yard_1 e <> x then failwithf "sample1 %s" e

for e, x in samples_2 do
    if calc shunt_yard_2 e <> x then failwithf "sample2 %s" e

// 2020/18 [1]: 14006719520523L
source |> Seq.sumBy (calc shunt_yard_1) |> References.show date 1

// 2020/18 [2]: 545115449981968L
source |> Seq.sumBy (calc shunt_yard_2) |> References.show date 2
