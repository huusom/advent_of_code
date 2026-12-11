#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse (input: string seq) =
    input
    |> Seq.fold
        (fun (blocks: string list list) line ->
            if line = "" then
                [] :: blocks
            else
                match blocks with
                | [] -> [ [ line ] ]
                | hd :: tl -> (line :: hd) :: tl)
        []
    |> List.rev
    |> List.map List.rev
    |> List.filter (fun b -> not b.IsEmpty)

let mirrorScore allowSmudge (pattern: string list) =
    let h = List.length pattern
    let w = pattern[0].Length
    let rows = List.toArray pattern

    // vertical mirror: between columns i-1 and i, score i
    // horizontal mirror: between rows i-1 and i, score 100*i
    let rowDiffs (a: string) (b: string) =
        [ 0 .. w - 1 ] |> List.sumBy (fun j -> if a[j] = b[j] then 0 else 1)
    
    let vertical i =
        let d = min i (w - i)

        [ 0 .. d - 1 ]
        |> List.sumBy (fun k ->
            [ 0 .. h - 1 ]
            |> List.sumBy (fun r ->
                if rows[r][i - 1 - k] = rows[r][i + k] then 0 else 1))

    let horizontal i =
        let d = min i (h - i)

        [ 0 .. d - 1 ]
        |> List.sumBy (fun k -> rowDiffs rows[i - 1 - k] rows[i + k])

    let cands =
        [ if allowSmudge then
            yield! [ 1 .. w - 1 ] |> List.map (fun i -> vertical i) |> List.indexed |> List.choose (fun (idx, v) -> if v = 1 then Some(idx + 1) else None)
            yield! [ 1 .. h - 1 ] |> List.map horizontal |> List.indexed |> List.choose (fun (idx, v) -> if v = 1 then Some(100 * (idx + 1)) else None)
          else
            yield! [ 1 .. w - 1 ] |> List.choose (fun i -> if vertical i = 0 then Some i else None)
            yield! [ 1 .. h - 1 ] |> List.choose (fun i -> if horizontal i = 0 then Some(100 * i) else None) ]

    match cands with
    | [] -> 0
    | x :: _ -> x

// sanity: example
let ex =
    [ "#.##..##."
      "..#.##.#."
      "##......#"
      "##......#"
      "..#.##.#."
      "..##..##."
      "#.#.##.#."
      ""
      "#...##..#"
      "#....#..#"
      "..##..###"
      "#####.##."
      "#####.##."
      "..##..###"
      "#....#..#" ]

let exBlocks = parse ex

if exBlocks |> List.map (mirrorScore false) |> List.sum <> 405 then
    failwithf "example p1 = %d" (exBlocks |> List.map (mirrorScore false) |> List.sum)

// 2023/13 [1]
let blocks = parse source
blocks |> List.map (mirrorScore false) |> List.sum |> References.show date 1

if exBlocks |> List.map (mirrorScore true) |> List.sum <> 400 then
    failwithf "example p2 = %d" (exBlocks |> List.map (mirrorScore true) |> List.sum)

// 2023/13 [2]
blocks |> List.map (mirrorScore true) |> List.sum |> References.show date 2
