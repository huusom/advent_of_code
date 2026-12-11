#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date 


let chars =
    [| 'a' .. 'z' |]
    |> Array.filter (function
        | 'i'
        | 'o'
        | 'l' -> false
        | _ -> true)

let lookup = chars |> Array.pairwise |> Map.ofArray |> Map.add 'z' 'a'

let triples = [| 'a' .. 'z' |] |> Array.windowed 3 |> Set.ofArray

let tuples = chars |> Array.map (fun c -> [| c; c |]) |> Set.ofArray

let contains all one = Set.contains one all

let increase ch =
    function
    | false -> ch, false
    | true ->
        match Map.tryFind ch lookup with
        | Some 'a' -> 'a', true
        | Some x -> x, false
        | None -> failwithf "Cannot find %c" ch


let generate password =
    let n = Array.mapFoldBack increase password true |> fst
    Some(n, n)

let folder state tuple =
    match state with
    | 0 when contains tuples tuple -> 1 
    | 1 -> 2
    | 2 when contains tuples tuple -> 3
    | _ -> state

let validate password =
    password |> Array.windowed 3 |> Array.exists (contains triples)
    && password |> Array.windowed 2 |> Array.fold folder 0 |> (=) 3

// puzzle: 1 
// answer: cqjxxyzz
source
|> Array.ofSeq
|> Seq.unfold generate
|> Seq.skipWhile (validate >> not)
|> Seq.head
|> System.String
|> References.show date 1 

// puzzle: 2
// answer: cqkaabcc
"cqjxxyzz"
|> Array.ofSeq
|> Seq.unfold generate
|> Seq.skipWhile (validate >> not)
|> Seq.head
|> System.String
|> References.show date 2