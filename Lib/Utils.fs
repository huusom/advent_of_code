[<AutoOpen>]
module AdventOfCode.Lib.Utils

let huh a = failwithf "Huh: '%A'?" a
let nl = '\n'

let clone<'T> (obj:'T) = 
    let s = System.Text.Json.JsonSerializer.Serialize<'T>(obj)
    System.Text.Json.JsonSerializer.Deserialize<'T>(s)

