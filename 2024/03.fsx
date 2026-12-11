#load @"../references.fsx"
open System.Text.RegularExpressions

let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let rx_mul = Regex(@"mul\((\d+),(\d+)\)|do\(\)|don't\(\)")

let multiply (m: Match) =
    if m.Value.StartsWith "mul" then
        (int m.Groups[1].Value) * (int m.Groups[2].Value)
    else
        0

let folder (enabled, sum) (m: Match) =
    match (enabled, m.Value) with
    | _, "don't()" -> false, sum
    | _, "do()" -> true, sum
    | true, _ -> true, sum + multiply m
    | _ -> enabled, sum

// sanity: example
let ex = "xmul(2,4)%&mul[3,7]!@^do_not_mul(5,5)+mul(32,64]then(mul(11,8)mul(8,5))"

if rx_mul.Matches(ex) |> Seq.sumBy multiply <> 161 then
    failwith "example p1"

let ex2 =
    "xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))"

if rx_mul.Matches(ex2) |> Seq.fold folder (true, 0) |> snd <> 48 then
    failwith "example p2"

// 2024/03 [1]: 178538786
rx_mul.Matches(source) |> Seq.sumBy multiply |> References.show date 1

// 2024/03 [2]: 102467299
rx_mul.Matches(source) |> Seq.fold folder (true, 0) |> snd |> References.show date 2
