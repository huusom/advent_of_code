#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let add map (token: string) =
    let kv = token |> split ':'
    Map.add kv[0] kv[1] map

let insert map line = line |> split ' ' |> Seq.fold add map

let parse passports line =
    match passports with
    | [] -> insert Map.empty line :: []
    | _ when line = "" -> Map.empty :: passports
    | m :: rest -> insert m line :: rest

let between l u (v: string) = int v >= l && int v <= u

let rx pattern (v: string) = System.Text.RegularExpressions.Regex.IsMatch(v, pattern)

let rules kv =
    match kv with
    | ("byr", v) -> v |> between 1920 2020
    | ("iyr", v) -> v |> between 2010 2020
    | ("eyr", v) -> v |> between 2020 2030
    | ("hgt", h) ->
        match splitAt (h.Length - 2) h with
        | (v, "cm") -> v |> between 150 193
        | (v, "in") -> v |> between 59 76
        | _ -> false
    | ("hcl", h) -> rx "^#[0-9a-f]{6}$" h
    | ("ecl", e) -> rx "^(amb|blu|brn|gry|grn|hzl|oth)$" e
    | ("pid", p) -> rx @"^\d{9}$" p
    | ("cid", _) -> true
    | _ -> false

let is_valid_1 map =
    match Map.count map with
    | 8 -> true
    | 7 -> map |> Map.containsKey "cid" |> not
    | _ -> false

let is_valid_2 = Map.toSeq >> Seq.forall rules

let passports = source |> Seq.fold parse []

// 2020/04 [1]: 233
passports |> Seq.filter is_valid_1 |> Seq.length |> References.show date 1

// 2020/04 [2]: 111
passports |> Seq.filter is_valid_1 |> Seq.filter is_valid_2 |> Seq.length
|> References.show date 2
