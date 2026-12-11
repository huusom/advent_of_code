#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let rec reduce x =
    function
    | a :: b :: tl when a <> b && System.Char.ToLower a = System.Char.ToLower b ->
        reduce x tl
    | a :: tl -> reduce (a :: x) tl
    | _ -> x

let solve input =
    let mutable polymers = input |> Seq.toList
    let mutable units = 0

    while units <> List.length polymers do
        units <- List.length polymers
        polymers <- reduce [] polymers

    units

let remove polymer a =
    let A = System.Char.ToUpper a
    polymer |> Seq.filter (fun c -> c <> a && c <> A)

// 2018/05 [1]: 11108
source |> solve |> References.show date 1

// 2018/05 [2]: 5094
[ byte 'a' .. byte 'z' ]
|> Seq.map char
|> Seq.map (remove source)
|> Seq.map solve
|> Seq.min
|> References.show date 2
