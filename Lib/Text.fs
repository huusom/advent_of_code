[<AutoOpen>]
module AdventOfCode.Lib.Text

open System.Text.RegularExpressions

let split (c: char) (s: string) = s.Split([| c |])
let splitRemoveEmpty (c: char) (s: string) = s.Split([| c |], System.StringSplitOptions.RemoveEmptyEntries)

let stringify: seq<char> -> System.String = Seq.toArray >> System.String

let substrings i (s: string) = (s.Substring(0, i)), (s.Substring(i))

let replace (a: string) b (s: string) = s.Replace(a, b)

let tokenize (rx: Regex) line =
    let m = rx.Match line

    if not m.Success then
        None
    else
        m.Groups
        |> Seq.cast<Group>
        |> Seq.skip 1
        |> Seq.map (fun g -> g.Value)
        |> Seq.toArray
        |> Some

let trim (a: string) = a.Trim()

let strRev (a: string) =
    a |> Seq.rev |> Seq.toArray |> System.String


let (|Rx|_|) pattern input =
    let m = Regex(pattern).Match(input)

    if m.Success then
        [ for g in m.Groups -> g.Value ]
        |> List.tail
        |> Some
    else
        None

let (/.) s i = substrings i s
let (=~) (i:string) p = Regex.IsMatch(i, p)


module Ascii =
    let add (c: char) (b: byte) = b + (byte c)
    let sub (c: char) (b: byte) = b - (byte c)

    let byteify (text: string) =
        System.Text.Encoding.ASCII.GetBytes text

    let stringify (bytes: byte []) =
        System.Text.Encoding.ASCII.GetString(bytes)
