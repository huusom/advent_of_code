module AdventOfCode.``2015``.``19``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Lib\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

type Calibration =
    { Replacements: (string * string) list
      Indexes: Map<string, int list>
      Starting: string }

let empty =
    { Replacements = []
      Starting = ""
      Indexes = Map.empty }

let parser cal =
    function
    | Rx "(\w+) => (\w+)" [ a; b ] ->
        { cal with
              Replacements = (a, b) :: cal.Replacements }
    | l when System.String.IsNullOrWhiteSpace l -> cal
    | l -> { cal with Starting = l }

let indexOfAll (start: string) (mol: string) =
    seq {
        let mutable i = start.IndexOf(mol, 0)

        while i > -1 do
            yield i
            i <- start.IndexOf(mol, i + 1)
    }
    |> Seq.toList

let addIndexes cal =
    function
    | (n, _) when Map.containsKey n cal.Indexes -> cal
    | (n, _) ->
        { cal with
              Indexes = Map.add n (indexOfAll cal.Starting n) cal.Indexes }

let init input = input |> Seq.fold parser empty

let withIndexes cal =
    Seq.fold addIndexes cal cal.Replacements

let molecules cal =
    seq {
        for (a, b) in cal.Replacements do
            let rx = System.Text.RegularExpressions.Regex(a)

            for i in Map.find a cal.Indexes do
                yield rx.Replace(cal.Starting, b, 1, i)
    }
    |> Seq.distinct
    |> Seq.toList

let rev cal =
    { cal with
          Replacements =
              cal.Replacements
              |> List.map (fun (a, b) -> (strRev b), (strRev a))
          Starting = cal.Starting |> strRev }

let reduce cal =
    let rx =
        cal.Replacements
        |> List.map fst
        |> String.concat "|"
        |> sprintf "(%s)"
        |> System.Text.RegularExpressions.Regex

    let eval (m: System.Text.RegularExpressions.Match) =
        cal.Replacements
        |> List.find (fst >> (=) m.Value)
        |> snd

    let mutable c = 0
    let mutable t = cal.Starting
    while t <> "e" do
        t <- rx.Replace(t, eval, 1)
        c <- c + 1
    c

let source = File.load 19

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact>]
    let ``puzzle 1 is correct`` () =
        source
        |> init
        |> withIndexes
        |> molecules
        |> Seq.length
        |> should equal 509

    [<Fact(Skip = "Not Yet!")>]
    let ``puzzle 2 is correct`` () =
        source
        |> init
        |> rev
        |> reduce
        |> should equal 195
