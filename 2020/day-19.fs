module AdventOfCode.``2020``.``19``

#if INTERACTIVE
#load @"..\Tools\references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif


open FsUnit.Xunit
open AdventOfCode.Tools

let source = File.load 19 |> Seq.toList

let puzzle_1 = 0

let puzzle_2 = 0



let ``have source file`` () =
    source |> Seq.isEmpty |> should equal false


let ``puzzle 1 is correct`` () = puzzle_1 |> should equal 0


let ``puzzle 2 is correct`` () = puzzle_2 |> should equal 0

let data =
    [ "0: 4 1 5"
      "1: 2 3 | 3 2"
      "2: 4 4 | 5 5"
      "3: 4 5 | 5 4"
      "4: \"a\""
      "5: \"b\"" ]

let parse input =
    input
    |> List.map (split ':')
    |> List.map (fun a -> a.[0], a.[1])
    |> Map.ofList

let rules = parse data

let rec apply rules token =
    match Map.tryFind token rules with
    | None -> ""
    | Some r ->
        match r with
        | Rx "\"(\w)\"" [ a ] -> a
        | Rx "(\d+) (\d+) \| (\d+) (\d+)" lst ->
            lst
            |> List.map (apply rules)
            |> function [ a; b; c; d ] -> sprintf "(?:%s%s|%s%s)" a b c d | _ -> failwith "Huh?"
        | Rx "(\d+) (\d+)" lst -> lst |> List.map (apply rules) |> String.concat ""
        | _ -> r

let eval rules =
    Map.find "0" rules
    |> split ' '
    |> Seq.map (apply rules)
    |> String.concat ""

let rules' = source.[..131] |> parse 



