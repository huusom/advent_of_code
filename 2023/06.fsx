#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse input =
    input
    |> Seq.toList
    |> List.map (splitRemoveEmpty ' ' >> Seq.tail)

// number of hold times a with a * (time - a) > distance (contiguous range)
let wins time distance =
    let winsAt (a: int64) = a * (time - a) > distance

    // binary search smallest a in [1, time/2] with winsAt a
    let rec search lo hi =
        if lo = hi then
            lo
        else
            let mid = (lo + hi) / 2L

            if winsAt mid then
                search lo mid
            else
                search (mid + 1L) hi

    let lo = search 1L (time / 2L)

    if winsAt lo then
        time - 2L * lo + 1L
    else
        0L

// sanity: example
let ex = [ "Time:      7  15   30"; "Distance:  9  40  200" ]

let exData =
    parse ex |> List.map (Seq.map int64)

if
    Seq.map2 wins exData[0] exData[1]
    |> Seq.reduce (*)
    <> 288L
then
    failwith "example p1 wrong"

// 2023/06 [1]: 1710720
let data = parse source |> List.map (Seq.map int64)

data
|> fun l -> Seq.map2 wins l[0] l[1]
|> Seq.reduce (*)
|> References.show date 1

if
    parse ex
    |> List.map (String.concat "" >> int64)
    |> fun l -> wins l[0] l[1]
    <> 71503L
then
    failwith "example p2 wrong"

// 2023/06 [2]: 35349468
parse source
|> List.map (String.concat "" >> int64)
|> fun l -> wins l[0] l[1]
|> References.show date 2
