#load @"../references.fsx"
#load "intcode.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

// 2019/05 [1]: 9219874
source
|> IntCode.parse
|> fun prg -> IntCode.run { prg with input = [ 1 ] }
|> (fun r -> r.output |> List.head)
|> References.show date 1

// 2019/05 [2]: 5893654
source
|> IntCode.parse
|> fun prg -> IntCode.run { prg with input = [ 5 ] }
|> (fun r -> r.output |> List.head)
|> References.show date 2
