[<AutoOpen>]
module AdventOfCode.Lib.Utils

open System.Text.RegularExpressions

let huh a = failwithf "Huh: '%A'?" a
let nl = '\n'

let (=~) p (i:string)  = Regex.IsMatch(i, p)

let (|Rx|_|) pattern input =
    let m = Regex(pattern).Match(input)

    if m.Success then
        [ for g in m.Groups -> g.Value ]
        |> List.tail
        |> Some
    else
        None
