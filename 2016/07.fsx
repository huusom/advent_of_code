#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let partition (input: string) =
    let a = input.Split [| '['; ']' |]

    let sn =
        [ for x in 0 .. 2 .. a.Length - 1 -> a[x] ]
        |> String.concat "|"

    let hn =
        [ for x in 1 .. 2 .. a.Length - 1 -> a[x] ]
        |> String.concat "|"

    sn, hn

let source =
    File.linesFor date |> Seq.map partition |> Seq.cache

let abba input =
    input
    |> Seq.windowed 4
    |> Seq.exists (function
        | [| a; b; c; d |] -> a = d && b = c && a <> b
        | _ -> false)

let tls (sn, hn) = (abba sn) && not (abba hn)

let ssl (sn, hn: string) =
    sn
    |> Seq.windowed 3
    |> Seq.choose (function
        | [| a; c; b |] when a = b && a <> c -> Some(toString [ c; a; c ])
        | _ -> None)
    |> Seq.exists hn.Contains

// 2016/07 [1]: 105
source
|> Seq.filter tls
|> Seq.length
|> References.show date 1

// 2016/07 [2]: 258
source
|> Seq.filter ssl
|> Seq.length
|> References.show date 2
