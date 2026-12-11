#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let tokenize input = input |> splitRemoveEmpty ' ' |> Seq.map (int)

let possible (input: int seq) =
    let i = input |> Seq.sortDescending
    let h = i |> Seq.head
    let t = i |> Seq.tail |> Seq.sum

    if t > h then Some input else None


let possible' (a: int[,]) =
    seq {
        a[*, 0]
        a[*, 1]
        a[*, 2]
    }
    |> Seq.map Seq.sortDescending
    |> Seq.choose possible


// 2016/03 [1]: 1050
source
|> Seq.map tokenize
|> Seq.choose possible
|> Seq.length
|> References.show date 1 


// 2016/03 [2]: 1921
source
|> Seq.map tokenize
|> Seq.chunkBySize 3
|> Seq.map array2D
|> Seq.collect possible'
|> Seq.length
|> References.show date 2 
