#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let explode (n: int) =
    n |> string |> Seq.map int |> Seq.pairwise

let lt (a, b) = a <= b
let eq (a, b) = a = b

let first number =
    let p = number |> explode
    let x = p |> Seq.forall lt
    let y = p |> Seq.exists eq
    x && y

let second number =
    let p = number |> explode
    let x = p |> Seq.forall lt

    let y =
        p
        |> Seq.filter eq
        |> Seq.groupBy id
        |> Seq.map (snd >> Seq.length)
        |> Seq.exists ((=) 1)

    x && y

// 2019/04 [1]: 931
[ 272091 .. 815432 ] |> Seq.filter first |> Seq.length |> References.show date 1

// 2019/04 [2]: 609
[ 272091 .. 815432 ] |> Seq.filter second |> Seq.length |> References.show date 2
