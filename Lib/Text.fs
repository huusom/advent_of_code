module AdventOfCode.Lib.Text

open System.Text.RegularExpressions

let splitOn (c: char) (s: string) = s.Split c

let splitOnRemoveEmpty (c: char) (s: string) =
    s.Split(c, System.StringSplitOptions.RemoveEmptyEntries)

let splitAt i (s: string) = (s.Substring(0, i)), (s.Substring(i))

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

let select (rx: Regex) input =
    rx.Matches(input)
    |> Seq.collect (fun m -> m.Groups |> Seq.tail)
    |> Seq.map (fun g -> g.Value)


let trim (a: string) = a.Trim()

let rev (a: string) =
    a |> Seq.rev |> Seq.toArray |> System.String

let toBytes (a: string) = System.Text.Encoding.ASCII.GetBytes a
let fromBytes (a: byte[]) = System.Text.Encoding.ASCII.GetString a
let toString (a: char seq) = System.String.Concat a
