#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let eval c =
    if c >= 'a' && c <= 'z' then
        int c - 96
    else
        int c - 65 + 27

// sanity: example
let ex =
    [ "vJrwpWtwJgWrhcsFMMfFFhFp"
      "jqHRNqRjqzjGDLGLrsFMfFZSrLrFZsSL"
      "PmmdzqPrVvPwwTWBwg"
      "wMqvLMZHhHMvwLHjbvcjnnSBnvTQFn"
      "ttgJtRGJQctTZtZT"
      "CrZsJsPPZsGzwwsLwLmpwMDw" ]

if
    ex
    |> Seq.map (fun (s: string) -> splitAt (s.Length / 2) s)
    |> Seq.map (fun (l, r) -> Set.intersect (Set.ofSeq l) (Set.ofSeq r))
    |> Seq.concat
    |> Seq.sumBy eval
    <> 157
then
    failwith "example p1 wrong"

// 2022/03 [1]: 7817
source
|> Seq.map (fun (s: string) -> splitAt (s.Length / 2) s)
|> Seq.map (fun (l, r) -> Set.intersect (Set.ofSeq l) (Set.ofSeq r))
|> Seq.concat
|> Seq.sumBy eval
|> References.show date 1

// 2022/03 [2]: 2444
source
|> Seq.chunkBySize 3
|> Seq.map (Seq.map Set.ofSeq >> Set.intersectMany)
|> Seq.concat
|> Seq.sumBy eval
|> References.show date 2
