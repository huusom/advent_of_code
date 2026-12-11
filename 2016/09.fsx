#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> Seq.head

let rec decompress (s: string) =
    match s.IndexOf '(' with
    | -1 -> s.Length
    | i ->
        let _, r = splitAt i s

        let j = r.IndexOf ')'

        let m =
            r.Substring(1, j - 1)
            |> split 'x'
            |> Array.map int

        i
        + m[0] * m[1]
        + decompress (r.Substring(j + 1 + m[0]))

let rec decompress' (s: string) =
    match s.IndexOf '(' with
    | -1 -> uint64 s.Length
    | i ->
        let _, r = splitAt i s

        let j = r.IndexOf ')'

        let m =
            r.Substring(1, j - 1)
            |> split 'x'
            |> Array.map int

        (uint64 i)
        + ((uint64 m[1]) * decompress' (r.Substring(j + 1, m[0])))
        + decompress' (r.Substring(j + 1 + m[0]))

// 2016/09 [1]: 70186
source |> decompress |> References.show date 1

// 2016/09 [2]: 10915059201
source |> decompress' |> References.show date 2
