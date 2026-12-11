#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date |> split ',' |> Seq.map int

let mi = Seq.min source
let ma = Seq.max source

let fuel source pos = Seq.sumBy (fun crab -> abs(crab - pos)) source

let triangular_number n =
    if n % 2 = 1 then (n * (n + 1)) / 2 else n / 2 + n / 2 * n

let fuel' source pos =
    Seq.sumBy (fun crab -> triangular_number(abs(crab - pos))) source

// 2021/07 [1]: 344735
[ mi .. ma ] |> Seq.minBy (fuel source) |> fuel source |> References.show date 1

// 2021/07 [2]: 96798233
[ mi .. ma ] |> Seq.minBy (fuel' source) |> fuel' source |> References.show date 2
