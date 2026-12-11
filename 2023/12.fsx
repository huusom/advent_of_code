#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

// count arrangements of a spring pattern with given group lengths, memoized
let countArrangements (pattern: string) (groups: int list) =
    let n = pattern.Length
    let m = groups.Length
    let memo = System.Collections.Generic.Dictionary<int * int, int64>()

    // ways to place groups k..m-1 into pattern[i..], with position i the
    // earliest a group may start (previous group ended at i-1 or earlier)
    let rec f i k =
        if k = m then
            if i >= n then
                1L
            else
                match memo.TryGetValue((i, k)) with
                | true, v -> v
                | _ ->
                    let v =
                        if Seq.forall (fun (c: char) -> c <> '#') pattern[i ..] then 1L else 0L

                    memo[(i, k)] <- v
                    v
        else
            match memo.TryGetValue((i, k)) with
            | true, v -> v
            | _ ->
                let len = groups[k]

                // place a group of length len starting at i
                let at =
                    let rec ok p =
                        if p = i + len then
                            if i + len = n || pattern[i + len] <> '#' then f (i + len + 1) (k + 1) else 0L
                        elif pattern[p] = '.' then
                            0L
                        else
                            ok (p + 1)

                    if i + len > n then 0L else ok i

                // leave position i empty (only if not a forced '#')
                let skip =
                    if i >= n || pattern[i] = '#' then 0L else f (i + 1) k

                let v = at + skip
                memo[(i, k)] <- v
                v

    f 0 0

let parse (line: string) =
    let parts = line.Split ' '
    parts[0], parts[1].Split ',' |> Array.map int |> List.ofArray

let solve mult (line: string) =
    let pat, groups = parse line

    let pat' =
        [ 1 .. mult ] |> List.map (fun _ -> pat) |> String.concat "?"

    let groups' = [ 1 .. mult ] |> List.map (fun _ -> groups) |> List.concat

    countArrangements pat' groups'

// sanity: example
let ex =
    [ "???.### 1,1,3"
      ".??..??...?##. 1,1,3"
      "?#?#?#?#?#?#?#? 1,3,1,6"
      "????.#...#... 4,1,1"
      "????.######..#####. 1,6,5"
      "?###???????? 3,2,1" ]

if ex |> List.sumBy (solve 1) <> 21L then
    failwithf "example p1 = %d" (ex |> List.sumBy (solve 1))

// 2023/12 [1]
source |> Seq.sumBy (solve 1) |> References.show date 1

if ex |> List.sumBy (solve 5) <> 525152L then
    failwith "example p2 wrong"

// 2023/12 [2]
source |> Seq.sumBy (solve 5) |> References.show date 2
