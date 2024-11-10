module AdventOfCode.``2016``.``14``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open System.Security.Cryptography
open FSharp.Collections.ParallelSeq

let source = File.text 14 

let md5 = MD5.Create()

let all_equal =
    function
    | [| a; b; c |] -> a = b && a = c
    | [| a; b; c; d; e |] -> a = b && a = c && a = d && a = e
    | _ -> false

let hex_map =
    [ 0uy .. 255uy ]
    |> List.map (fun b -> b, (b.ToString("x2")))
    |> Map.ofSeq

let get_string (bytes: byte array) =
    bytes
    |> Array.map (fun b -> hex_map.Item b)
    |> System.String.Concat

let get_bytes (str: string) = System.Text.Encoding.ASCII.GetBytes str

let rec compute_hash n text =
    let hash = get_bytes text |> md5.ComputeHash |> get_string
    if n = 0 then hash else compute_hash (n - 1) hash

let compute_pad salt stretch =
    let mutable current = 0

    let mutable map_idx =
        [ 0..15 ]
        |> List.map (fun i -> i.ToString("x2")[1])
        |> List.map (fun c -> c, [])
        |> Map.ofList

    let mutable set_idx = Set.empty

    while set_idx.Count < 64 && current < 1000000 do
        let hash =
            sprintf "%s%i" salt current
            |> compute_hash stretch

        match hash
              |> Seq.windowed 3
              |> PSeq.tryFind all_equal
              |> Option.map Array.head
            with
        | None -> ()
        | Some three ->
            map_idx <- Map.add three (current :: (Map.find three map_idx)) map_idx

            let fives = hash |> Seq.windowed 5 |> PSeq.filter all_equal

            if fives |> Seq.isEmpty |> not then
                for five in fives do
                    for idx in Map.find (Seq.head five) map_idx do
                        let delta = current - idx

                        if delta > 0 && delta < 1000 then
                            set_idx <- Set.add idx set_idx


        current <- current + 1

    set_idx |> Set.toList |> List.sort


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    // [<Fact(Timeout = 5 * 1000)>]
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        compute_pad source 0
        |> List.item 63
        |> should equal 15035

    [<Fact>]
    let ``puzzle 2 is correct`` () =
            compute_pad source 2016
            |> List.item 63
            |> should equal 19968
