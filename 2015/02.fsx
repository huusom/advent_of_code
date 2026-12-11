#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date


let parse = split 'x' >> Seq.map (int)

let calc values =
    values
    |> Seq.toList
    |> function
        | [ l; w; h ] ->
            [ l * w; w * h; h * l ]
            |> fun l -> (List.sum l) * 2 + (List.min l)
        | _ -> failwith "Huh?"

let ribbon m =
    let a =
        m
        |> Seq.sort
        |> Seq.take 2
        |> Seq.map (fun x -> x + x)
        |> Seq.sum

    let b = m |> Seq.fold (*) 1
    a + b

// puzzle 1 
// answer: 1586300
source
|> Seq.map (parse >> calc)
|> Seq.sum
|> References.show date 1 

// puzzle 2 
// answer: 3737498
source
|> Seq.map (parse >> ribbon)
|> Seq.sum
|> References.show date 2
