#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let hash size rounds lenghts =
    let arr = Array.init size id
    let buf = Array.copy arr
    let mutable current = 0
    let mutable skip = 0

    let reverse n =
        Array.blit arr 0 buf 0 size

        for i in [ 0 .. n - 1 ] do
            arr[(current + i) % size] <- buf[(current + n - i - 1) % size]


    for _ in 1..rounds do
        for l in lenghts do
            reverse l
            current <- current + l + skip
            skip <- skip + 1

    arr

source
|> split ','
|> Array.map int
|> hash 256 1
|> Array.take 2
|> Array.map int
|> Array.reduce (*)
|> References.show date 1

seq {
    yield! source |> Seq.map (byte >> int)
    yield! [ 17; 31; 73; 47; 23 ]
}
|> hash 256 64
|> Array.map byte
|> Array.chunkBySize 16
|> Array.map (Array.reduce (^^^))
|> System.Convert.ToHexStringLower
|> References.show date 2
