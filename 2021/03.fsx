#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let source =
    File.linesFor date
    |> Seq.map (Seq.map (int >> (+) -48) >> Seq.toArray)
    |> Seq.cache

let bits source =
    let len = Seq.length source / 2

    source
    |> Seq.reduce (Array.map2 (+))
    |> Array.map (fun v -> if v >= len then 1 else 0)

let to_int bits =
    let l = Array.length bits - 1
    bits |> Array.mapi (fun i f -> f * pown 2 (l - i)) |> Seq.sum

let flip = Array.map ((^^^) 1)

let filter m (arr: int array seq) i =
    match Seq.length arr with
    | 1 -> arr
    | l ->
        let s = arr |> Seq.sumBy (fun a -> a[i])
        let f = if (l - s) > s then 0 else 1
        arr |> Seq.filter (fun a -> m a[i] f)

// 2021/03 [1]: 2261546
let g = source |> bits |> to_int
let e = source |> bits |> flip |> to_int
g * e |> References.show date 1

// 2021/03 [2]: 6775520
let width = Seq.head source |> Array.length

let o =
    [ 0 .. width - 1 ] |> Seq.fold (filter (=)) source |> Seq.head |> to_int

let c =
    [ 0 .. width - 1 ] |> Seq.fold (filter (<>)) source |> Seq.head |> to_int

o * c |> References.show date 2
