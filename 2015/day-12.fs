module AdventOfCode.``2015``.``12``
#if INTERACTIVE

System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

#load @"..\Tools\references.fsx"
#endif


open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools
open System.Text.Json

let source = File.text 12

let rec calc1 (e:JsonElement) =
    match e.ValueKind with 
    | JsonValueKind.Number -> e.GetInt32()
    | JsonValueKind.Array -> e.EnumerateArray() |> Seq.map calc1 |> Seq.sum
    | JsonValueKind.Object -> e.EnumerateObject() |> Seq.map (fun p -> calc1 p.Value) |> Seq.sum
    | _ -> 0

let rec calc2 (e:JsonElement) =
    match e.ValueKind with 
    | JsonValueKind.Number -> e.GetInt32()
    | JsonValueKind.Array -> e.EnumerateArray() |> Seq.map calc2 |> Seq.sum
    | JsonValueKind.Object -> 
        let v = e.EnumerateObject()         |> Seq.map (fun p -> p.Value)
        if Seq.exists (fun x -> x.ToString() = "red") v then 0 else v |> Seq.map calc2 |> Seq.sum
    | _ -> 0


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]    
    let ``puzzle 1 is correct`` () =
        source 
        |> JsonDocument.Parse
        |> fun d -> d.RootElement
        |> calc1
        |> should equal 119433


    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () =
        source
        |> JsonDocument.Parse
        |> fun d -> d.RootElement
        |> calc2
        |> should equal 68466

