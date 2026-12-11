#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

type Memory =
    { mutable s: int
      mutable p: int
      m: int array }

let init inst = { s = 0; p = 0; m = Seq.toArray inst }

let jump memory =
    if memory.p >= memory.m.Length then
        None
    else
        let p = memory.p
        let o = memory.m[p]
        memory.m[p] <- memory.m[p] + 1
        memory.p <- p + o
        memory.s <- memory.s + 1
        Some(memory.s, memory)

let jump' memory =
    if memory.p >= memory.m.Length then
        None
    else
        let p = memory.p
        let o = memory.m[p]
        memory.m[p] <- memory.m[p] + if o >= 3 then -1 else 1
        memory.p <- p + o
        memory.s <- memory.s + 1
        Some(memory.s, memory)

// 2017/05 [1]: 388611
source
|> Seq.map int
|> init
|> Seq.unfold jump
|> Seq.last
|> References.show date 1

// 2017/05 [2]: 27763113
source
|> Seq.map int
|> init
|> Seq.unfold jump'
|> Seq.last
|> References.show date 2
