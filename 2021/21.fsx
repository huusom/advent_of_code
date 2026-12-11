#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

let (|Int|_|) (s: string) =
    match System.Int32.TryParse(s) with
    | true, v -> Some v
    | _ -> None

let positions =
    source
    |> Seq.choose (fun line ->
        match line with
        | Rx @"^Player \d+ starting position: (\d+)$" [ Int p ] -> Some p
        | _ -> None)
    |> Seq.toList

let inline (%%) i n =
    match i % n with
    | 0 -> n
    | x -> x

let move (p, s) m =
    let p' = (p + m) %% 10
    (p', s + p')

// deterministic dice part
let play (p1, p2) =
    let rec loop round p1 p2 dice =
        if snd p1 >= 1000 then
            (round - 1) * 3 * snd p2
        elif snd p2 >= 1000 then
            (round - 1) * 3 * snd p1
        else
            let roll = List.sum [ dice .. (dice + 2) ]

            if round % 2 = 1 then
                loop (round + 1) (move p1 roll) p2 ((dice + 3) %% 100)
            else
                loop (round + 1) p1 (move p2 roll) ((dice + 3) %% 100)

    loop 1 p1 p2 1

// part 2: (3-die roll sum -> frequency)
let rolls = [ (3, 1); (4, 3); (5, 6); (6, 7); (7, 6); (8, 3); (9, 1) ]

type Memoize = System.Collections.Generic.Dictionary<string, (int64 * int64)>

let diracGame (memoize: Memoize) p1 p2 =
    let rec work p1 s1 p2 s2 is_p1 =
        let k = sprintf "%d,%d,%d,%d,%b" p1 s1 p2 s2 is_p1

        if memoize.ContainsKey(k) then
            memoize.[k]
        elif s1 >= 21 then
            (1L, 0L)
        elif s2 >= 21 then
            (0L, 1L)
        else
            let mutable w1 = 0L
            let mutable w2 = 0L

            for roll, freq in rolls do
                if is_p1 then
                    let p = (p1 + roll) %% 10
                    let wins1, wins2 = work p (s1 + p) p2 s2 false
                    w1 <- w1 + int64 freq * wins1
                    w2 <- w2 + int64 freq * wins2
                else
                    let p = (p2 + roll) %% 10
                    let wins1, wins2 = work p1 s1 p (s2 + p) true
                    w1 <- w1 + int64 freq * wins1
                    w2 <- w2 + int64 freq * wins2

            memoize.[k] <- (w1, w2)
            (w1, w2)

    work (fst p1) 0 (fst p2) 0 true

// sanity: example positions 4 and 8
if play ((4, 0), (8, 0)) <> 739785 then
    failwith "deterministic example wrong"

let exW1, exW2 = diracGame (Memoize()) (4, 0) (8, 0)

if exW1 <> 444356092776315L || exW2 <> 341960390180808L then
    failwith "dirac example wrong"

let p1 :: p2 :: [] = positions

// 2021/21 [1]: 802452
play ((p1, 0), (p2, 0)) |> References.show date 1

// 2021/21 [2]: 270005289024391
let w1, w2 = diracGame (Memoize()) (p1, 0) (p2, 0)
max w1 w2 |> References.show date 2
