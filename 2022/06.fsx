#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let find size (input: string) =
    (input
     |> Seq.windowed size
     |> Seq.findIndex (Set.ofArray >> Set.count >> (=) size))
    + size

// sanity: example
if find 4 "bvwbjplbgvbhsrlpgdmjqwftvncz" <> 5 then
    failwith "example p1 wrong"

if find 14 "nznrnfrfntjfmvfwmzdfjlvtqnbhcprsg" <> 29 then
    failwith "example p2 wrong"

// 2022/06 [1]: 1566
find 4 source |> References.show date 1

// 2022/06 [2]: 2265
find 14 source |> References.show date 2
