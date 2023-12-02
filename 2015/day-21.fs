module AdventOfCode.``2015``.``21``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 21

type Gear =
    { Name: string
      Cost: int
      Dmg: int
      AC: int }

let gear n c d a = { Name = n; Cost = c; Dmg = d; AC = a }

let combine g1 g2 =
    gear (sprintf "%s %s" g1.Name g2.Name) (g1.Cost + g2.Cost) (g1.Dmg + g2.Dmg) (g1.AC + g2.AC)

let parse =
    function
    | Rx "(\w+[^:] ?\+?\d?)\s+(\d+)\s+(\d+)\s+(\d+)" [ n; c; d; a ] -> gear (Text.trim n) (int c) (int d) (int a)
    | s -> failwithf "Huh: '%s'" s

let weapons =
    @"Dagger        8     4       0
      Shortsword   10     5       0
      Warhammer    25     6       0
      Longsword    40     7       0
      Greataxe     74     8       0"
    |> Text.splitOn '\n'
    |> Seq.map parse

let armors =
    @"Leather      13     0       1
      Chainmail    31     0       2
      Splintmail   53     0       3
      Bandedmail   75     0       4
      Platemail   102     0       5
      None          0     0       0"
    |> Text.splitOn '\n'
    |> Seq.map parse

let rings =
    @"Damage +1    25     1       0
      Damage +2    50     2       0
      Damage +3   100     3       0
      Defense +1   20     0       1
      Defense +2   40     0       2
      Defense +3   80     0       3
      None          0     0       0"
    |> Text.splitOn '\n'
    |> Seq.map parse

let success gear =
    let boss =
        (gear.Dmg - 2)
        |> max 1
        |> float
        |> (/) 103.
        |> ceil

    let hero =
        (9 - gear.AC)
        |> max 1
        |> float
        |> (/) 100.
        |> ceil

    hero >= boss

let combos =
    seq {
        for w in weapons do
            for a in armors do
                for r in rings do
                    for l in rings do
                        if l.Name <> "None" && l <> r then
                            seq {
                                w
                                a
                                r
                                l
                            }
                            |> Seq.reduce combine
    }


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        combos
        |> Seq.filter success
        |> Seq.minBy (fun g -> g.Cost)
        |> fun g -> g.Cost
        |> should equal 121


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        combos
        |> Seq.filter (success >> not)
        |> Seq.maxBy (fun g -> g.Cost)
        |> fun g -> g.Cost
        |> should equal 201
