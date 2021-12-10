module AdventOfCode.``2021``.``10``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 10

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
        | _ -> (Some c), s
    else
        (err, s)

let check_line line = Seq.fold check_char (None, []) line

let value =
    function
    | ')' -> 3
    | ']' -> 57
    | '}' -> 1197
    | '>' -> 25137
    | x -> huh x

let cost s c =
    match c with
    | '(' -> 1L
    | '[' -> 2L
    | '{' -> 3L
    | '<' -> 4L
    | x -> huh x
    |> (+) (s * 5L)

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.choose (check_line >> fst)
        |> Seq.sumBy value
        |> should equal 344193


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> Seq.map check_line
        |> Seq.filter (fst >> Option.isNone)
        |> Seq.map (snd >> Seq.fold cost 0L)
        |> Seq.sort
        |> fun s -> Seq.skip ((Seq.length s) / 2) s
        |> Seq.head
        |> should equal 3241238967L
