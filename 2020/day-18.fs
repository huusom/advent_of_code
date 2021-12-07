module AdventOfCode.``2020``.``18``

#if INTERACTIVE
#load @"..\Tools\references.fsx"
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

open FsUnit.Xunit
open Xunit
open System.Text.RegularExpressions
open AdventOfCode.Tools

let source = File.load 18

let rx = Regex @"\d+|[+*()]"

let tokenize input = [ for m in rx.Matches input -> m.Value ]

let prec =
    function
    | "*"
    | "+" -> 1
    | _ -> -1

let prec' =
    function
    | "*" -> 1
    | "+" -> 2
    | _ -> -1

let pop_while p s =
    let rec pop ls =
        function
        | x :: xs when (p x) -> pop (x :: ls) xs
        | xs -> ls, xs

    pop [] s

let shunt_yard_1 (s, q) token =
    // printfn "t:%s s:%10A q:%A" token s q
    match token with
    | "(" -> ("(" :: s), q
    | ")" ->
        match pop_while ((<>) "(") s with
        | a, ("(" :: b)
        | a, b -> b, (a @ q)
    | t when prec t < 0 -> s, (t :: q)
    | op ->
        let splitter op' = (prec op) <= (prec op')
        let a, b = pop_while splitter s
        (op :: b), (a @ q)

let shunt_yard_2 (s, q) token =
    // printfn "t:%s s:%10A q:%A" token s q
    match token with
    | "(" -> ("(" :: s), q
    | ")" ->
        match pop_while ((<>) "(") s with
        | a, ("(" :: b)
        | a, b -> b, (a @ q)
    | t when prec' t < 0 -> s, (t :: q)
    | op ->
        let splitter op' = (prec' op) < (prec' op')
        let a, b = pop_while splitter s
        (op :: b), (a @ q)

let parse shunt tokens =
    tokens
    |> List.fold shunt ([], [])
    |> fun (stack, queue) -> (List.rev queue) @ stack

let reduce op =
    function
    | b :: a :: r -> (op a b) :: r
    | x -> failwithf "wtf: %A" x

let eval s =
    function
    | "+" -> reduce (+) s
    | "*" -> reduce (*) s
    | t -> (int64 t) :: s

let calc shunt = tokenize >> parse shunt >> List.fold eval [] >> List.head

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> Seq.isEmpty |> should equal false

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source |> Seq.sumBy (calc shunt_yard_1) |> should equal 14006719520523L

    [<Fact>]
    let ``puzzle 2 is correct`` () =
        source |> Seq.sumBy (calc shunt_yard_2) |> should equal 545115449981968L


    [<Theory>]
    [<InlineData("1 + 2 * 3 + 4 * 5 + 6", 231L)>]
    [<InlineData("1 + (2 * 3) + (4 * (5 + 6))", 51L)>]
    [<InlineData("2 * 3 + (4 * 5)", 46L)>]
    [<InlineData("5 + (8 * 3 + 9 + 3 * 4 * 3)", 1445L)>]
    [<InlineData("5 * 9 * (7 * 3 * 3 + 9 * 3 + (8 + 6 * 4))", 669060L)>]
    [<InlineData("((2 + 4 * 9) * (6 + 9 * 8 + 6) + 6) + 2 + 4 * 2", 23340L)>]
    let ``puzzle 2 tests`` (expression, expected) = expression |> calc shunt_yard_2 |> should equal expected


    [<Theory>]
    [<InlineData("1 + 2 * 3 + 4 * 5 + 6", 71L)>]
    [<InlineData("1 + (2 * 3) + (4 * (5 + 6))", 51L)>]
    [<InlineData("2 * 3 + (4 * 5)", 26L)>]
    [<InlineData("5 + (8 * 3 + 9 + 3 * 4 * 3)", 437L)>]
    [<InlineData("5 * 9 * (7 * 3 * 3 + 9 * 3 + (8 + 6 * 4))", 12240L)>]
    [<InlineData("((2 + 4 * 9) * (6 + 9 * 8 + 6) + 6) + 2 + 4 * 2", 13632L)>]
    let ``puzzle 1 tests`` (expression, expected) = expression |> calc shunt_yard_1 |> should equal expected
