#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let test =
    @"The first floor contains a hydrogen-compatible microchip and a lithium-compatible microchip.
The second floor contains a hydrogen generator.
The third floor contains a lithium generator.
The fourth floor contains nothing relevant."
        .Split '\n'

open System.Collections.Generic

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
    | [ _ ] -> true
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
        |> Arith.subsets
        |> List.filter (List.isEmpty >> not)
        |> List.filter (fun l -> List.length l <= 2 && valid l)

    [ for e' in d[factory.E] do
        for n' in n do
            (e', n') ]
    |> List.choose (tryMove factory)

let finish factory =
    [ for e in 0 .. 2 -> List.isEmpty factory.F[e] ]
    |> List.forall id

// admissible heuristic: every item needs (3 - floor) upward floors,
// costing at least 2 elevator moves per floor
let heuristic (f: Factory) =
    f.F
    |> Array.indexed
    |> Array.sumBy (fun (fl, items) -> items.Length * 2 * (3 - fl))

let key (f: Factory) =
    [ for fl in 0 .. f.F.Length - 1 do
        for (n, g) in f.F[fl] -> sprintf "%s%c%i" n (if g then 'G' else 'C') fl ]
    |> String.concat ","
    |> sprintf "%i|%s" f.E

let run factory =
    // A*: queue of (state, g) ordered by g + h. The heuristic is not
    // consistent (a two-item move drops h by 4), so keep best-g per state
    // and allow re-opening instead of first-visit pruning.
    let q = System.Collections.Generic.PriorityQueue<Factory * int, int>()
    let bestG = Dictionary<string, int>()

    bestG[key factory] <- 0
    q.Enqueue((factory, 0), heuristic factory)
    let mutable answer = -1

    while answer < 0 do
        let f, g = q.Dequeue()

        if finish f then
            answer <- g
        elif g <= bestG[key f] then
            for n in next f do
                let k = key n

                match bestG.TryGetValue k with
                | (true, bg) when bg <= g + 1 -> ()
                | _ ->
                    bestG[k] <- g + 1
                    q.Enqueue((n, g + 1), g + 1 + heuristic n)

    answer

let errata factory =
    factory.F[0] <-
        [ ("el", true)
          ("el", false)
          ("di", true)
          ("di", false) ]
        @ factory.F[0]

    factory

// the statement example needs 11 steps
if (test |> parse |> run) <> 11 then References.unreachable "example 11"

// 2016/11 [1]: 33
source |> parse |> run |> References.show date 1

// 2016/11 [2]: 57
source |> parse |> errata |> run |> References.show date 2
