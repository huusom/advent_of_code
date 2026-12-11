#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let parse = split ' '

let get registers name =
    Map.tryFind name registers |> Option.defaultValue 0

let highest: Map<string, int> -> int = Map.values >> Seq.max

let eval (m, registers) (tokens: string array) =
    let r0 = get registers tokens[0]
    let r1 = get registers tokens[4]
    let v0 = System.Convert.ToInt32(tokens[2])
    let v1 = System.Convert.ToInt32(tokens[6])

    let ok =
        match tokens[5] with
        | "==" -> r1 = v1
        | "!=" -> r1 <> v1
        | ">" -> r1 > v1
        | ">=" -> r1 >= v1
        | "<" -> r1 < v1
        | "<=" -> r1 <= v1
        | _ -> failwithf "Uknown tokens %s" tokens[5]

    let v =
        match ok, tokens[1] with
        | true, "dec" -> Some(r0 - v0)
        | true, "inc" -> Some(r0 + v0)
        | _ -> None

    match v with
    | None -> m, registers
    | Some v -> (max m v), Map.add tokens[0] v registers

let high, registers = source |> Seq.map parse |> Seq.fold eval (0, Map.empty)

// 2017/08 [1]: 4416
registers |> highest |> References.show date 1

// 2017/08 [2]: 5199
high |> References.show date 2
