#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let curve (data: char []) : char [] =
    seq {
        yield! data
        yield '0'

        yield!
            data
            |> Array.rev
            |> Seq.map (function
                | '0' -> '1'
                | _ -> '0')
    }
    |> Array.ofSeq

let rec fill size (state: char []) =
    if state.Length < size then
        fill size (curve state)
    else
        state[.. size - 1]

let rec checksum (data: char []) =
    let a =
        data
        |> Seq.chunkBySize 2
        |> Seq.map (function
            | [| x; y |] when x = y -> '1'
            | _ -> '0')
        |> Array.ofSeq

    if a.Length % 2 = 0 then checksum a else a

// 2016/16 [1]: 00100111000101111
source.ToCharArray() |> fill 272 |> checksum |> toString |> References.show date 1

// 2016/16 [2]: 11101110011100110
source.ToCharArray() |> fill 35651584 |> checksum |> toString |> References.show date 2
