module AdventOfCode.``2015``.``16``
#if INTERACTIVE

System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 16

let parse =
    function
    | Rx "(Sue \d+): (.+)" [ s; k ] ->
        s,
        (k
         |> Text.splitOn ','
         |> Seq.map
             (function
             | Rx "(\w+): (\d+)" [ n; d ] -> n, (int d)
             | s -> failwithf "Huh: '%s'?" s)
         |> Set.ofSeq)
    | s -> failwithf "Huh: '%s'?" s

let tape =
    @"children: 3
cats: 7
samoyeds: 2
pomeranians: 3
akitas: 0
vizslas: 0
goldfish: 5
trees: 3
cars: 2
perfumes: 1"
    |> Text.splitOn '\n'
    |> Seq.map
        (function
        | Rx "(\w+): (\d+)" [ n; d ] -> n, (int d)
        | ln -> failwithf "Huh: '%s'?" ln)
    |> Set.ofSeq

let find filter =
    source
    |> Seq.map parse
    |> Seq.filter filter
    |> Seq.head
    |> fst

let valid tape =
    function
    | ("cats", x) -> x > 7
    | ("trees", x) -> x > 3
    | ("pomeranians", x) -> x < 3
    | ("goldfish", x) -> x < 5
    | point -> Set.contains point tape

type Test(output: Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        find (fun (_, s) -> Set.isSubset s tape)
        |> should equal "Sue 373"

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () =
        find (fun (_, s) -> Seq.forall (valid tape) s)
        |> should equal "Sue 373"
