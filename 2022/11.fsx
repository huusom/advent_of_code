#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex
open System.Numerics

type Items = System.Collections.Generic.List<BigInteger>

type Monkey =
    { items: Items
      test: bigint
      if_true: int
      if_false: int
      operation: string
      mutable inspected: bigint }

let to_bigint n = n |> int |> bigint

let parse (input: string[]) =
    { items =
        [ for m in System.Text.RegularExpressions.Regex.Matches(input[1], "(\d+)") do
            to_bigint m.Groups[1].Value ]
        |> Items
      test = to_bigint (input[3].Substring(21))
      if_true = int (input[4].Substring(29))
      if_false = int (input[5].Substring(30))
      operation = input[2].Substring(19)
      inspected = bigint.Zero }

let eval worry monkey =
    let score =
        match monkey.operation with
        | Rx @"^old \* (\d+)" [ n ] -> Seq.map (fun i -> worry(i * to_bigint n)) monkey.items
        | Rx @"^old \+ (\d+)" [ n ] -> Seq.map (fun i -> worry(i + to_bigint n)) monkey.items
        | "old * old" -> Seq.map (fun i -> worry(i * i)) monkey.items
        | x -> References.unreachable x

    score
    |> Seq.map (fun i ->
        if i % monkey.test = BigInteger.Zero then
            monkey.if_true, i
        else
            monkey.if_false, i)
    |> Seq.toList

let round worry (monkeys: Monkey[]) =
    for monkey in monkeys do
        let score = eval worry monkey

        for m, i in score do
            monkeys[m].items.Add i

        monkey.inspected <- monkey.inspected + bigint monkey.items.Count
        monkey.items.Clear()

    monkeys

let exec worry rounds (monkeys: Monkey[]) =
    Seq.init rounds id
    |> Seq.fold (fun ms _ -> round worry ms) monkeys
    |> Seq.map (fun m -> m.inspected)
    |> Seq.sortDescending
    |> Seq.take 2
    |> Seq.reduce (*)

let monkeys () =
    source |> Seq.chunkBySize 7 |> Seq.map parse |> Seq.toArray

// sanity: example
let exMonkeys () =
    """Monkey 0:
  Starting items: 79, 98
  Operation: new = old * 19
  Test: divisible by 23
    If true: throw to monkey 2
    If false: throw to monkey 3

Monkey 1:
  Starting items: 54, 65, 75, 74
  Operation: new = old + 6
  Test: divisible by 19
    If true: throw to monkey 2
    If false: throw to monkey 0

Monkey 2:
  Starting items: 79, 60, 97
  Operation: new = old * old
  Test: divisible by 13
    If true: throw to monkey 1
    If false: throw to monkey 3

Monkey 3:
  Starting items: 74
  Operation: new = old + 3
  Test: divisible by 17
    If true: throw to monkey 0
    If false: throw to monkey 1""".Split('\n')
    |> Seq.chunkBySize 7
    |> Seq.map parse
    |> Seq.toArray

let worry1 (b: BigInteger) = b / bigint 3

if exec worry1 20 (exMonkeys ()) <> bigint 10605 then
    failwith "example p1 wrong"

// 2022/11 [1]: 54036
exec worry1 20 (monkeys ()) |> References.show date 1

// part 2 uses modulo to keep numbers small
let worry2Modulo (ms: Monkey[]) =
    ms |> Seq.map (fun m -> m.test) |> Seq.reduce (*)

let worry2 m (b: BigInteger) = b % m

let ems = exMonkeys ()

if exec (worry2 (worry2Modulo ems)) 10000 ems <> bigint 2713310158L then
    failwith "example p2 wrong"

// 2022/11 [2]: 13237873355
let m2 = monkeys ()
exec (worry2 (worry2Modulo m2)) 10000 m2 |> References.show date 2
