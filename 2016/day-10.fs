module AdventOfCode.``2016``.``10``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 10

type Bot =
    { Values: int list
      Low: string
      High: string }

let empty = { Values = []; Low = ""; High = "" }
let insert b v = { b with Values = v :: b.Values }

let add b v map =
    match Map.tryFind b map with
    | None -> Map.add b (insert empty v) map
    | Some b' -> Map.add b (insert b' v) map

let set b l h map =
    match Map.tryFind b map with
    | None -> Map.add b { empty with Low = l; High = h } map
    | Some b' -> Map.add b { b' with Low = l; High = h } map

let parse map =
    function
    | Rx @"value (\d+) goes to (\w+ \d+)" [ v; b ] -> add b (int v) map
    | Rx @"(\w+ \d+) gives low to (\w+ \d+) and high to (\w+ \d+)" [ b; l; h ] -> set b l h map
    | x -> huh x

let rec eval stop map =
    match Map.tryFindKey (fun (n: string) b -> (n.StartsWith "bot") && (b.Values.Length = 2)) map with
    | None -> map
    | Some n ->
        let b = Map.find n map

        stop (n, b)

        map
        |> add b.Low (List.min b.Values)
        |> add b.High (List.max b.Values)
        |> Map.add n { b with Values = [] }
        |> eval stop

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        let stop (n, b) =
            if b.Values = [ 61; 17 ] then
                failwithf "%s" n

        (fun () ->
            source
            |> Seq.fold parse Map.empty
            |> eval stop
            |> ignore)
        |> should (throwWithMessage "bot 181") typeof<System.Exception>


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let output = source |> Seq.fold parse Map.empty |> eval ignore

        [ "output 0"; "output 1"; "output 2" ]
        |> List.collect (fun k -> (Map.find k output).Values)
        |> List.reduce (*)
        |> should equal 12567
