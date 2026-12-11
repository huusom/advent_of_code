#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse (input: string seq) =
    input |> Seq.map (fun (l: string) -> l.Split ' ' |> Array.map int |> Array.toList)

let isSafe (levels: int list) =
    let deltas = levels |> List.pairwise |> List.map (fun (a, b) -> b - a)

    ((List.forall (fun x -> x < 0) deltas) || (List.forall (fun x -> x > 0) deltas))
    && (List.forall (fun x -> abs x >= 1 && abs x <= 3) deltas)

let withDampener (levels: int list) =
    seq {
        yield levels

        for i in 0 .. levels.Length - 1 do
            yield List.removeAt i levels
    }
    |> Seq.exists isSafe

// sanity: example
let ex =
    [ "7 6 4 2 1"
      "1 2 7 8 9"
      "9 7 6 2 1"
      "1 3 2 4 5"
      "8 6 4 1 4"
      "1 3 6 7 9" ]

if ex |> parse |> Seq.filter isSafe |> Seq.length <> 2 then
    failwith "example p1"

if ex |> parse |> Seq.filter withDampener |> Seq.length <> 4 then
    failwith "example p2"

// 2024/02 [1]: 490
source |> parse |> Seq.filter isSafe |> Seq.length |> References.show date 1

// 2024/02 [2]: 536
source |> parse |> Seq.filter withDampener |> Seq.length |> References.show date 2
