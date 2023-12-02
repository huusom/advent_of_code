module AdventOfCode.``2022``.``10``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 10

let test =
    @"noop
addx 3
addx -5"
    |> Text.splitOn nl

let large =
    @"addx 15
addx -11
addx 6
addx -3
addx 5
addx -1
addx -8
addx 13
addx 4
noop
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx 5
addx -1
addx -35
addx 1
addx 24
addx -19
addx 1
addx 16
addx -11
noop
noop
addx 21
addx -15
noop
noop
addx -3
addx 9
addx 1
addx -3
addx 8
addx 1
addx 5
noop
noop
noop
noop
noop
addx -36
noop
addx 1
addx 7
noop
noop
noop
addx 2
addx 6
noop
noop
noop
noop
noop
addx 1
noop
noop
addx 7
addx 1
noop
addx -13
addx 13
addx 7
noop
addx 1
addx -33
noop
noop
noop
addx 2
noop
noop
noop
addx 8
noop
addx -1
addx 2
addx 1
noop
addx 17
addx -9
addx 1
addx 1
addx -3
addx 11
noop
noop
addx 1
noop
addx 1
noop
noop
addx -13
addx -19
addx 1
addx 3
addx 26
addx -30
addx 12
addx -1
addx 3
addx 1
noop
noop
noop
addx -9
addx 18
addx 1
addx 2
noop
noop
addx 9
noop
noop
noop
addx -1
addx 2
addx -37
addx 1
addx 3
noop
addx 15
addx -21
addx 22
addx -6
addx 1
noop
addx 2
addx 1
noop
addx -10
noop
noop
addx 20
addx 1
addx 2
addx 2
addx -6
addx -11
noop
noop
noop"
    |> Text.splitOn nl

let state = System.Collections.Generic.Dictionary<int, int>()

let cycle (x, c) =
    state.Add(c + 1, x)
    (x, c + 1)

let update x' (x, c) = (x + x', c)

let parse state =
    function
    | Rx @"addx (-?\d+)" [ x ] -> state |> cycle |> cycle |> update (int x)
    | _ -> state |> cycle

let run input =
    state.Clear()
    input |> Seq.fold parse (1, 0) |> ignore
    state

let count (state: System.Collections.Generic.Dictionary<int, int>) =
    [ for c in 20..40..220 do
          state[c] * c ]
    |> List.sum

let render (state: System.Collections.Generic.Dictionary<int, int>) =
    [ for y in 0..5 do
          [ for x in (y * 40 + 1) .. (y * 40 + 40) do
                state[x] ] ]
    |> List.map (List.mapi (fun i x -> if abs (x - i) <= 1 then '#' else '.'))
    |> List.map Text.toString

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source |> run |> count |> should equal 14060

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> run
        |> render
        |> should
            equal
            [ "###...##..###..#..#.####.#..#.####...##."
              "#..#.#..#.#..#.#.#..#....#.#..#.......#."
              "#..#.#..#.#..#.##...###..##...###.....#."
              "###..####.###..#.#..#....#.#..#.......#."
              "#....#..#.#....#.#..#....#.#..#....#..#."
              "#....#..#.#....#..#.#....#..#.####..##.." ]
