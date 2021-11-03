module AdventOfCode.``2015``.``04``

open FsUnit.Xunit
open Xunit

open System
open System.Text
open System.Security.Cryptography
open Xunit.Abstractions
open AdventOfCode.Lib
open FSharp.Collections.ParallelSeq

#if INTERACTIVE
#load @"..\Lib\references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

let source = File.text 4

let md5 = MD5.Create()

let startsWith prefix line = (line : string).StartsWith(prefix:string)

let hash n = 
    sprintf "%s%i" source n
    |> Encoding.UTF8.GetBytes
    |> md5.ComputeHash
    |> BitConverter.ToString


type Test(output: ITestOutputHelper) =

    [<Fact>]
    let ``have source file`` () =
        source |> Seq.isEmpty |> should equal false

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        [| 0 .. 10000000 |]
        |> Seq.find (hash >> startsWith "00-00-0")
        |> should equal 282749


    [<Fact(Skip = "Long running time.")>]
    let ``puzzle 2 is correct`` () =
        [| 0 .. 10000000 |]
        |> Seq.find (hash >> startsWith "00-00-00")
        |> should equal 9962624

