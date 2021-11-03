module AdventOfCode.``2015``.``09``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open Xunit.Abstractions
open AdventOfCode.Lib
open AdventOfCode.Lib.Strings

let source = File.load 9

let data =
    @"London to Dublin = 464
London to Belfast = 518
Dublin to Belfast = 141"
    |> Strings.split '\n'

let parse =
    function
    | Rx "(\w+) to (\w+) = (\d+)" [ f; t; d ] ->
        seq {
            ((f, t), (int d))
            ((t, f), (int d))
        }
    | _ -> failwith "Huh?"

let routes input =
    input |> Seq.map parse |> Seq.concat |> Map.ofSeq

let paths map =
    map
    |> Map.toSeq
    |> Seq.map (fst >> fst)
    |> Seq.distinct
    |> Seq.toList
    |> Sets.perms

let add a b =
    match a, b with
    | None, _
    | _, None -> None
    | (Some x), (Some y) -> Some(x + y)

let cost prices trip =
    trip
    |> Seq.pairwise
    |> Seq.map (fun t -> Map.tryFind t prices)
    |> Seq.fold add (Some 0)


let find f data =
    let prices = data |> routes
    prices |> paths |> Seq.choose (cost prices) |> f


type Test(output: ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (equal "")

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source |> find Seq.min |> should equal 141

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source |> find Seq.max |> should equal 736
