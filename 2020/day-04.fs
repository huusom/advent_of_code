module AdventOfCode.``2020``.``04``

#if INTERACTIVE
#load @"../Lib/references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 4

let add map (token:string) =
    let kv = token |> Text.splitOn ':'
    Map.add kv.[0] kv.[1] map

let insert map line = line |> Text.splitOn ' ' |> Seq.fold (add) map

let parse passports line =
    match passports with
    | [] -> (insert Map.empty line) :: []
    | _ when line = "" -> Map.empty :: passports
    | m :: rest -> (insert m line) :: rest

let between l u (v: string) = (int v) >= l && (int v) <= u

let rules kv =
    match kv with
    | ("byr", v) -> v |> between 1920 2020
    | ("iyr", v) -> v |> between 2010 2020
    | ("eyr", v) -> v |> between 2020 2030
    | ("hgt", h) ->
        match Text.splitAt (h.Length - 2) h with
        | (v, "cm") -> v |> between 150 193
        | (v, "in") -> v |> between 59 76
        | _ -> false
    | ("hcl", h) -> "^#[0-9a-f]{6}$" =~ h //Regex.IsMatch(h, "^#[0-9a-f]{6}$")
    | ("ecl", e) -> "^(amb|blu|brn|gry|grn|hzl|oth)$" =~e 
    | ("pid", p) -> @"^\d{9}$" =~p 
    | ("cid", _) -> true
    | _ -> false

let is_valid_1 map =
    match Map.count map with
    | 8 -> true
    | 7 -> map |> Map.containsKey "cid" |> not
    | _ -> false

let is_valid_2 = Map.toSeq >> Seq.forall rules

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.fold parse []
        |> Seq.filter is_valid_1
        |> Seq.length
        |> should equal 233

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.fold parse []
        |> Seq.filter is_valid_1
        |> Seq.filter is_valid_2
        |> Seq.length
        |> should equal 111