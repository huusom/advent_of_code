#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

type Rule =
    { Dest: int64
      Src: int64
      Len: int64 }

// maps as an ordered chain: list of rule lists
let parse (lines: string[]) =
    let blocks =
        lines
        |> Array.fold
            (fun (blocks: Rule list list) line ->
                if line = "" then
                    blocks
                elif line.Contains "map:" then
                    [] :: blocks
                else
                    let nums =
                        [ for m in System.Text.RegularExpressions.Regex.Matches(line, @"(\d+)") ->
                            int64 m.Groups[1].Value
                            ]

                    match blocks with
                    | hd :: tl -> ({ Dest = nums[0]; Src = nums[1]; Len = nums[2] } :: hd) :: tl
                    | [] -> blocks) // seed line before first map
            []

    blocks |> List.rev |> List.map List.rev

let applyRule rule (a, b) =
    // intersect range [a,b] with rule source range
    let lo = max a rule.Src
    let hi = min b (rule.Src + rule.Len - 1L)

    if lo > hi then
        []
    else
        [ lo - rule.Src + rule.Dest, hi - rule.Src + rule.Dest ]

let applyMap (rules: Rule list) ranges =
    let intersect rule (a, b) =
        let lo = max a rule.Src
        let hi = min b (rule.Src + rule.Len - 1L)
        if lo > hi then None else Some(lo, hi)

    [ for (a, b) as full in ranges do
        let intersections =
            rules
            |> List.choose (fun r -> intersect r full)
            |> List.sortBy fst

        // unmapped leftovers (still in source coordinates)
        let mutable cur = a

        for cLo, cHi in intersections do
            if cur < cLo then
                yield (cur, cLo - 1L)

            cur <- max cur (cHi + 1L)

        if cur <= b then
            yield (cur, b)

        // mapped parts (translated to destination coordinates)
        for r in rules do
            yield! applyRule r full ]
    |> List.sortBy fst

let chain maps ranges = List.fold (fun rs m -> applyMap m rs) ranges maps

let eval (lines: string[]) =
    let maps = parse lines
    let seedLine = lines[0]

    let nums =
        [ for m in System.Text.RegularExpressions.Regex.Matches(seedLine, @"(\d+)") ->
            int64 m.Groups[1].Value ]

    let p1 =
        nums
        |> List.map (fun s -> chain maps [ (s, s) ] |> List.minBy fst |> fst)
        |> List.min

    let ranges =
        nums |> List.chunkBySize 2 |> List.map (fun r -> r[0], r[0] + r[1] - 1L)

    let p2 = chain maps ranges |> List.minBy fst |> fst
    p1, p2

// sanity: example
let ex =
    """seeds: 79 14 55 13

seed-to-soil map:
50 98 2
52 50 48

soil-to-fertilizer map:
0 15 37
37 52 2
39 0 15

fertilizer-to-water map:
49 53 8
0 11 42
42 0 7
57 7 4

water-to-light map:
88 18 7
18 25 70

light-to-temperature map:
45 77 23
81 45 19
68 64 13

temperature-to-humidity map:
0 69 1
1 0 69

humidity-to-location map:
60 56 37
56 93 4"""
        .Split('\n')

if eval ex <> (35L, 46L) then
    failwithf "example wrong: %A" (eval ex)

let (p1, p2) = eval (List.ofSeq source |> List.toArray)
p1 |> References.show date 1
p2 |> References.show date 2
