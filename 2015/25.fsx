#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date 

let codegen (coord, code) =
    let next = (code * 252533L) % 33554393L

    match coord with
    | (1, c) -> (c + 1, 1), next
    | (r, c) -> (r - 1, c + 1), next

let rec find state coord =
    let next = codegen state

    if coord = (fst next) then
        snd next
    else
        find next coord

// puzzle: 1 
// answer: 8997277L
find ((1, 1), 20151125L) (3010, 3019)
|> References.show date 1 

