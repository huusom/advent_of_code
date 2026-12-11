#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date 

let parse =
    function
    | Regex.Rx @"(\w+) to (\w+) = (\d+)" [ f; t; d ] ->
        seq {
            ((f, t), (int d))
            ((t, f), (int d))
        }
    | x -> failwith "%A"

let routes input =
    input |> Seq.map parse |> Seq.concat |> Map.ofSeq

let paths map =
    map
    |> Map.toSeq
    |> Seq.map (fst >> fst)
    |> Seq.distinct
    |> Seq.toList
    |> Arith.permutations

let add a b =
    match a, b with
    | None, _
    | _, None -> None
    | (Some x), (Some y) -> Some(x + y)

let cost prices trip =
    trip
    |> Seq.pairwise
    |> Seq.map (fun t -> Map.tryFind t prices)
    |> Seq.fold add (Some 0)


let find f data =
    let prices = data |> routes
    prices |> paths |> Seq.choose (cost prices) |> f


// puzzle: 1
// answer: 141
source |> find Seq.min |> References.show date 1

// puzzle: 1
// answer: 736
source |> find Seq.max |> References.show date 2
