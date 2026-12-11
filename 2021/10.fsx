#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let check_char (err, s) c =
    if Option.isNone err then
        match c, s with
        | '(', _
        | '[', _
        | '{', _
        | '<', _ -> None, c :: s
        | ')', c' :: s' when c' = '(' -> None, s'
        | ']', c' :: s' when c' = '[' -> None, s'
        | '}', c' :: s' when c' = '{' -> None, s'
        | '>', c' :: s' when c' = '<' -> None, s'
        | _ -> Some c, s
    else
        err, s

let check_line line = Seq.fold check_char (None, []) line

let value =
    function
    | ')' -> 3
    | ']' -> 57
    | '}' -> 1197
    | '>' -> 25137
    | x -> References.unreachable x

let cost s c =
    match c with
    | '(' -> 1L
    | '[' -> 2L
    | '{' -> 3L
    | '<' -> 4L
    | x -> References.unreachable x
    |> (+) (s * 5L)

// 2021/10 [1]: 344193
source |> Seq.choose (check_line >> fst) |> Seq.sumBy value
|> References.show date 1

// 2021/10 [2]: 3241238967L
source
|> Seq.map check_line
|> Seq.filter (fst >> Option.isNone)
|> Seq.map (snd >> Seq.fold cost 0L)
|> Seq.sort
|> fun s -> Seq.skip (Seq.length s / 2) s
|> Seq.head
|> References.show date 2
