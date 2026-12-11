module Regex

open System.Text.RegularExpressions

let matches pattern line =
    Regex.Matches(line, pattern) |> Seq.cast<Match>

let tryMatch pattern line =
    let m = Regex(pattern).Match(line)
    if m.Success then Some m else None

let (|Rx|_|) pattern line =
    tryMatch pattern line
    |> Option.map (fun m -> List.tail [ for x in m.Groups -> x.Value ])

let replace (pattern: string) (replacement: string) =
    let rx = Regex(pattern)
    fun line -> rx.Replace(line, replacement)
