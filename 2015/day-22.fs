module AdventOfCode.``2015``.``22``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 22

let grimoire =
    [ "Magic Missile", ((53, 0), (4, 0, 0))
      "Drain", ((73, 0), (2, 2, 0))
      "Shield", ((113, 6), (0, 0, 0))
      "Poison", ((173, 6), (3, 0, 0))
      "Recharge", ((229, 5), (0, 0, 101)) ]
    |> Map.ofList

type Game =
    { effects: (string * int) list
      heroHp: int
      bossHp: int
      bossDmg: int
      heroMana: int
      result: int
      spent: int
      easy: bool }

let empty =
    { effects = []
      heroHp = 0
      bossHp = 0
      bossDmg = 0
      heroMana = 0
      result = 0
      spent = 0
      easy = true }

let cast game spell =
    let _, (d, h, m) = Map.find spell grimoire

    { game with
          bossHp = game.bossHp - d
          heroHp = game.heroHp + h
          heroMana = game.heroMana + m }

let hasEffect game spell =
    List.exists (fst >> (=) spell) game.effects

let updateEffects =
    List.choose
        (function
        | (_, 1) -> None
        | (n, r) -> Some(n, r - 1))

let updateResult =
    function
    | g when g.result = 0 && g.bossHp <= 0 -> { g with result = 1 }
    | g when g.result = 0 && g.heroHp <= 0 -> { g with result = -1 }
    | g -> g

let evalEffects game =
    if game.easy then
        game
    else
        { game with heroHp = game.heroHp - 1 }
    |> function
        | game when game.result <> 0 -> game
        | game ->
            let g =
                game.effects
                |> List.map fst
                |> List.fold cast game

            { g with effects = updateEffects g.effects }
            |> updateResult

let evalHero spell =
    function
    | game when game.result <> 0 -> game
    | g ->
        match Map.find spell grimoire with
        | (cost, _), _ when cost > g.heroMana -> g
        | (cost, 0), _ -> cast { g with heroMana = g.heroMana - cost; spent = g.spent + cost } spell
        | (cost, r), _ ->
            { g with
                  heroMana = g.heroMana - cost
                  effects = (spell, r) :: g.effects
                  spent = g.spent + cost }
        |> updateResult

let evalBoss =
    function
    | game when game.result <> 0 -> game
    | g ->
        match hasEffect g "Shield" with
        | true -> { g with heroHp = g.heroHp - (g.bossDmg - 7) }
        | false -> { g with heroHp = g.heroHp - g.bossDmg }
        |> updateResult

let evalRound game spell =
    game
    |> evalEffects
    |> evalHero spell
    |> evalEffects
    |> evalBoss

let eval game = List.fold evalRound game

let result print game =
#if DEBUG
    print (sprintf "%A" game)
#endif
    game.result

let spellCosts =
    grimoire
    |> Map.toList
    |> List.map (fun (n, ((c, _), _)) -> c, n)

let castable game =
    let currentEffects =
        game.effects |> updateEffects |> List.map fst

    spellCosts
    |> List.choose
        (function
        | c, _ when c > game.heroMana -> None
        | _, n when List.contains n currentEffects -> None
        | _, n -> Some n)

let breathFirstSearch game =
    let q =
        System.Collections.Generic.Queue([ game ])

    let mutable result = None
    let mutable cheapest = 100000

    while q.Count > 0 do
        let current = q.Dequeue()

        for spell in castable current do
            let next = evalRound current spell

            if next.spent < cheapest then
                match next.result with
                | 0 -> q.Enqueue next
                | 1 ->
                    cheapest <- next.spent
                    result <- Some next
                | _ -> ()

    result


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``example 1`` () =
        [ "Poison"; "Magic Missile" ]
        |> eval { empty with bossHp = 13; bossDmg = 8; heroHp = 10; heroMana = 250 }
        |> result output.WriteLine
        |> should equal 1

    [<Fact>]
    let ``example 2`` () =
        [ "Recharge"; "Shield"; "Drain"; "Poison"; "Magic Missile" ]
        |> eval { empty with bossHp = 14; bossDmg = 8; heroHp = 10; heroMana = 250 }
        |> result output.WriteLine
        |> should equal 1


    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        { empty with heroHp = 50; heroMana = 500; bossHp = 58; bossDmg = 9 }
        |> breathFirstSearch
        |> Option.map (fun g -> g.spent)
        |> should equal (Some 1269)

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        { empty with
              heroHp = 50
              heroMana = 500
              bossHp = 58
              bossDmg = 9
              easy = false }
        |> breathFirstSearch
        |> Option.map (fun g -> g.spent)
        |> should equal (Some 1309)
