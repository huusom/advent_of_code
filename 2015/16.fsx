#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date


open Regex

let parse =
    function
    | Rx "(Sue \d+): (.+)" [ s; k ] ->
        s,
        (k
         |> split ','
         |> Seq.map (function
             | Rx "(\w+): (\d+)" [ n; d ] -> n, (int d)
             | s -> failwithf "Huh: '%s'?" s)
         |> Set.ofSeq)
    | s -> failwithf "Huh: '%s'?" s

let tape =
    @"children: 3
cats: 7
samoyeds: 2
pomeranians: 3
akitas: 0
vizslas: 0
goldfish: 5
trees: 3
cars: 2
perfumes: 1"
    |> split '\n'
    |> Seq.map (function
        | Rx "(\w+): (\d+)" [ n; d ] -> n, (int d)
        | ln -> failwithf "Huh: '%s'?" ln)
    |> Set.ofSeq

let find filter =
    source |> Seq.map parse |> Seq.filter filter |> Seq.head |> fst

let valid tape =
    function
    | ("cats", x) -> x > 7
    | ("trees", x) -> x > 3
    | ("pomeranians", x) -> x < 3
    | ("goldfish", x) -> x < 5
    | point -> Set.contains point tape

// puzzle: 1
// answer: 373
find (fun (_, s) -> Set.isSubset s tape) |> References.show date 1

// puzzle: 2
// answer: 260
find (fun (_, s) -> Seq.forall (valid tape) s) |> References.show date 2
