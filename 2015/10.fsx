#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let stringify (m: System.Text.RegularExpressions.Match) =
    sprintf "%i%c" m.Value.Length m.Value.[0]

let look_and_say s =
    Regex.matches @"(\d)\k<1>*" s |> Seq.map stringify |> String.concat ""


let rec find s =
    function
    | 0 -> String.length s
    | n -> find (look_and_say s) (n - 1)

// puzzle: 1
// answer: 492982
find source 40 |> References.show date 1


// puzzle: 2
// answer: 6989950
find source 50 |> References.show date 2
