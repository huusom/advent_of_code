module AdventOfCode.``2016``.``11``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 11

let test =
    @"The first floor contains a hydrogen-compatible microchip and a lithium-compatible microchip.
The second floor contains a hydrogen generator.
The third floor contains a lithium generator.
The fourth floor contains nothing relevant."
        .Split '\n'

type Factory =
    { E: int
      F: (string * bool) list array }

let parse input =
    let rx = System.Text.RegularExpressions.Regex @"(\w{2})[\w\-]+ ([mg])"

    let tokenize line =
        [ for m in rx.Matches line -> (m.Groups[1].Value, m.Groups[2].Value = "g") ]
        |> List.sort

    { E = 0
      F = input |> Seq.map tokenize |> Seq.toArray }

let valid =
    function
    | [] -> true
    | x :: [] -> true
    | lst when List.forall snd lst -> true
    | lst when List.forall (snd >> not) lst -> true
    | lst ->
        lst
        |> List.groupBy fst
        |> List.exists (function
            | (_, [ x ]) -> (snd >> not) x
            | _ -> false)
        |> not

let tryMove factory (e, n) =
    let f = Array.copy factory.F

    let floor_e = n @ f[e]
    let floor_E = List.filter (fun e -> not (List.contains e n)) f[factory.E]

    if (valid floor_E) && (valid floor_e) then
        f[e] <- List.sort floor_e
        f[factory.E] <- List.sort floor_E
        Some { E = e; F = f }
    else
        None

let next factory =
    let d = [ [ 1 ]; [ 0; 2 ]; [ 1; 3 ]; [ 2 ] ]

    let n =
        factory.F[factory.E]
        |> Math.combinations
        |> List.filter (fun l -> List.length l <= 2 && valid l)

    [ for e' in d[factory.E] do
          for n' in n do
              (e', n') ]
    |> List.choose (tryMove factory)


let finish factory =
    [ for e in 0..2 do
          List.isEmpty factory.F[e] ]
    |> List.forall id


let run factory =
    let q = System.Collections.Generic.PriorityQueue<Factory, int>()
    let h = System.Collections.Generic.HashSet<Factory>()

    let add f p =
        q.Enqueue(f, p)
        h.Add f |> ignore

    add factory 0

    while q.Peek() |> finish |> not do
        let _, f, p = q.TryDequeue()

        for n in next f do
            if not (h.Contains n) then add n (p + 1)

    q.TryDequeue()

let errata factory =
    factory.F[ 0 ] <-
        [ ("el", true)
          ("el", false)
          ("di", true)
          ("di", false) ]
        @ factory.F[0]

    factory




type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = "Slow")>]
    let ``puzzle 1 is correct`` () =
        let (_, _, steps) = source |> parse |> run
        steps |> should equal 33


    [<Fact(Skip = "Very slow")>]
    let ``puzzle 2 is correct`` () =
        let (_, _, steps) = source |> parse |> errata |> run
        steps |> should equal 57
