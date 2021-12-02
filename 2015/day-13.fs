module AdventOfCode.``2015``.``13``
#if INTERACTIVE

System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"..\Tools\references.fsx"
#endif


open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 13

let parse =
    function
    | Rx "(\w+) would lose (\d+) happiness units by sitting next to (\w+)."
      [ a; h; b ] -> ((a, b), -(int h))
    | Rx "(\w+) would gain (\d+) happiness units by sitting next to (\w+)."
      [ a; h; b ] -> ((a, b), (int h))
    | x -> failwithf "Huh: %s ?" x

let table input =
    input
    |> Seq.map parse
    |> Map.ofSeq

let cost m (a, b) =
    let x = Map.tryFind (a, b) m |> Option.defaultValue 0
    let y = Map.tryFind (b, a) m |> Option.defaultValue 0
    x + y

let happiness f guests =
    ((List.head guests), (List.last guests)) :: (List.pairwise guests)
    |> List.map f
    |> List.sum

let persons table =
    table
    |> Map.toSeq
    |> Seq.map (fst >> fst)
    |> Seq.distinct
    |> Seq.toList

let calc persons table =
    persons
    |> Math.perms
    |> Seq.map (happiness (cost table))
    |> Seq.max

type Test(output : Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``have source file``() = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct``() =
        let t = table source
        let p = persons t
        calc p t |> should equal 618

    [<Fact>]
    let ``puzzle 2 is correct``() =
        let t = table source
        let p = persons t
        calc ("Me" :: p) t |> should equal 601
