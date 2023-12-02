module AdventOfCode.``2022``.``11``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib


let source = File.load 11

let test =
    @"Monkey 0:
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
    If false: throw to monkey 1"
    |> Text.splitOn nl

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

let parse (input: string array) =
    { items =
        [ for m in System.Text.RegularExpressions.Regex.Matches(input[1], "(\\d+)") do
              to_bigint (m.Groups[1].Value) ]
        |> Items
      test = to_bigint (input[ 3 ].Substring(21))
      if_true = int (input[ 4 ].Substring(29))
      if_false = int (input[ 5 ].Substring(30))
      operation = input[ 2 ].Substring(19)
      inspected = bigint.Zero }


let eval worry monkey =
    let score =
        match monkey.operation with
        | Rx @"old \* (\d+)" [ n ] -> Seq.map (fun i -> worry (i * (to_bigint n))) monkey.items
        | Rx @"old \+ (\d+)" [ n ] -> Seq.map (fun i -> worry (i + (to_bigint n))) monkey.items
        | "old * old" -> Seq.map (fun i -> worry (i * i)) monkey.items
        | x -> huh x

    score
    |> Seq.map (fun i ->
        if i % monkey.test = BigInteger.Zero then
            monkey.if_true, i
        else
            monkey.if_false, i)
    |> Seq.toList

let print n monkeys =
    printfn "== After round %i ==" n
    Array.iteri (fun i m -> printfn "Monkey %i inspected items %O times." i m.inspected) monkeys
    printfn ""

let round worry (monkeys: Monkey array) n =

    for monkey in monkeys do
        let score = eval worry monkey

        for (m, i) in score do
            monkeys[ m ].items.Add (i)

        monkey.inspected <- monkey.inspected + (bigint monkey.items.Count)
        monkey.items.Clear()

    monkeys

let exec worry rounds input =
    [ 1..rounds ]
    |> List.fold (round worry) input
    |> Seq.map (fun m -> m.inspected)
    |> Seq.sortDescending
    |> Seq.take 2
    |> Seq.reduce (*)

let monkeys =
    source
    |> Seq.chunkBySize 7
    |> Seq.map parse
    |> Seq.toArray


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    let monkeys =
        source
        |> Seq.chunkBySize 7
        |> Seq.map parse
        |> Seq.toArray

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let worry (b: BigInteger) = b / (bigint 3)

        monkeys |> exec worry 20 |> should equal 54036

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let modulo =
            monkeys
            |> Seq.map (fun m -> m.test)
            |> Seq.reduce (*)

        let worry (b: BigInteger) = b % modulo

        monkeys
        |> exec worry 10000
        |> should equal (bigint 13237873355UL)
