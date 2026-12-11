#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date


// puzzle: 1 
// answer: 74
source
|> Seq.map
    (function
    | '(' -> 1
    | _ -> -1)
|> Seq.sum
|> References.show date 1 

// puzzle: 1 
// answer: 1795
source
|> Seq.map
    (function
    | '(' -> 1
    | _ -> -1)
|> Seq.scan (+) 0
|> Seq.takeWhile ((<>) (-1))
|> Seq.length
|> References.show date 2


