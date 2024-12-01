[<AutoOpen>]
module AdventOfCode.Lib.Utils

open System.Text.RegularExpressions

let [<Literal>] slowTest = "Slow Test"
let huh a = failwithf "Huh: '%A'?" a
let nl = '\n'

let (=~) p (i:string)  = Regex.IsMatch(i, p)

let (|Int|_|) input = match System.Int32.TryParse (input:string) with | true, i -> Some i | _ -> None  

let (|Rx|_|) pattern input =
    let m = Regex(pattern).Match(input)

    if m.Success then
        [ for g in m.Groups -> g.Value ]
        |> List.tail
        |> Some
    else
        None
