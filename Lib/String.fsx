[<AutoOpen>]
module String

let trim (s: string) = s.Trim()

let split c (s: string) = s.Split(c: char)

let splitRemoveEmpty (c: char) (s: string) =
    s.Split(c, System.StringSplitOptions.RemoveEmptyEntries)

let startsWith prefix line =
    (line: string).StartsWith(prefix: string)

let toString : seq<char> -> string = Seq.toArray >> System.String

/// (s[..i-1], s[i..])
let splitAt (i: int) (s: string) = s.Substring(0, i), s.Substring i

let rev (input: string) =
    input |> Seq.rev |> Array.ofSeq |> System.String
