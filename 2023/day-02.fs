module AdventOfCode.``2023``.``02``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib
open System.Text.RegularExpressions

let source = File.load 02

let test =
    @"Game 1: 3 blue, 4 red; 1 red, 2 green, 6 blue; 2 green
Game 2: 1 blue, 2 green; 3 green, 4 blue, 1 red; 1 green, 1 blue
Game 3: 8 green, 6 blue, 20 red; 5 blue, 4 red, 13 green; 5 green, 1 red
Game 4: 1 green, 3 red, 6 blue; 3 green, 6 red; 3 green, 15 blue, 14 red
Game 5: 6 red, 1 blue, 3 green; 2 blue, 1 red, 2 green"
        .Split
        nl

let balls color game =
    Regex.Matches(game, @"(\d+) " + color)
    |> Seq.map (fun m -> (int) m.Groups[1].Value)
    |> List.ofSeq

let is_possible r g b game =
    let reds = balls "red" game |> Seq.forall (fun n -> n <= r)
    let greens = balls "green" game |> Seq.forall (fun n -> n <= g)
    let blues = balls "blue" game |> Seq.forall (fun n -> n <= b)

    reds && greens && blues


let game_id game =
    Regex.Match(game, @"Game (\d+)").Groups[1].Value |> int

let powerOf game =
    let r = balls "red" game |> Seq.max
    let g = balls "green" game |> Seq.max
    let b = balls "blue" game |> Seq.max

    r * g * b



let eval game =
    let r = Text.select (Regex "(\d+) red") game |> Seq.map (int)
    let g = Text.select (Regex "(\d+) green") game |> Seq.map (int)
    let b = Text.select (Regex "(\d+) blue") game |> Seq.map (int)

    r, g, b

let valid r_min g_min b_min (r_values, g_values, b_values) =
    Seq.forall (fun r -> r <= r_min) r_values
    && Seq.forall (fun g -> g <= g_min) g_values
    && Seq.forall (fun b -> b <= b_min) b_values



type Test(output: Xunit.Abstractions.ITestOutputHelper) =

    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.filter (is_possible 12 13 14)
        |> Seq.sumBy game_id
        |> should equal 2632


    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source |> Seq.sumBy powerOf |> should equal 69629
