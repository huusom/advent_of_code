module AdventOfCode.``2021``.``21``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open System.Collections.Generic

let inline (%%) i n =
    match i % n with
    | 0 -> n
    | x -> x

let move (p, s) m =
    let p' = (p + m) %% 10
    (p', s + p')


let rolls = [ (3, 1); (4, 3); (5, 6); (6, 7); (7, 6); (8, 3); (9, 1) ]

type Memoize = Dictionary<string, (int64 * int64)>

let rec diracGame (memoize: Memoize) (p1, s1) (p2, s2) is_p1 =
    let stateKey = sprintf "%d,%d,%d,%d,%b" p1 s1 p2 s2 is_p1

    if memoize.ContainsKey(stateKey) then
        memoize.[stateKey]
    elif s1 >= 21 then
        (1L, 0L)
    elif s2 >= 21 then
        (0L, 1L)
    else
        let mutable w1 = 0L
        let mutable w2 = 0L

        for roll, freq in rolls do
            if is_p1 then
                let p = (p1 + roll) % 10
                let s = s1 + p + 1
                let (wins1, wins2) = diracGame memoize (p, s) (p2, s2) false
                w1 <- w1 + (int64 freq * wins1)
                w2 <- w2 + (int64 freq * wins2)
            else
                let p = (p2 + roll) % 10
                let s = s2 + p + 1
                let (wins1, wins2) = diracGame memoize (p1, s1) (p, s) true
                w1 <- w1 + (int64 freq * wins1)
                w2 <- w2 + (int64 freq * wins2)

        memoize.[stateKey] <- (w1, w2)
        (w1, w2)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        let mutable round = 1
        let mutable p1 = 7, 0
        let mutable p2 = 10, 0
        let mutable dice = 1

        while (snd p1) < 1000 && (snd p2) < 1000 do
            let roll = List.sum [ dice .. (dice + 2) ]

            if round % 2 = 1 then
                p1 <- move p1 roll
            else
                p2 <- move p2 roll

            round <- round + 1
            dice <- (dice + 3) %% 100

        (round - 1) * 3 * (snd p2) |> should equal 802452


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        diracGame (Memoize()) (6, 0) (9, 0) true |> fst |> should equal 270005289024391L
