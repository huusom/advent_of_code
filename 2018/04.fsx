#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let get_shifts (input: string seq) =
    let dict = System.Collections.Generic.Dictionary<string, int array>()
    let mutable current = "", 0

    for l in Seq.sort input do
        match l[19] with
        | 'G' -> current <- (l.Split(' ')[3]), (snd current)
        | 'f' -> current <- (fst current), (l.Substring(15, 2) |> int)
        | _ ->
            let k, s = current
            let t = l.Substring(15, 2) |> int

            if not (dict.ContainsKey k) then
                dict.Add(k, Array.create 60 0)

            for i in [ s .. (t - 1) ] do
                dict[k][i] <- dict[k][i] + 1

    dict
    |> Seq.map (function
        | KeyValue(k, v) -> (k.Substring(1) |> int), v)
    |> Seq.cache

let solve_by f guards =
    let g, m = guards |> Seq.maxBy (snd >> f)
    let x = m |> Array.max |> fun i -> Array.findIndex ((=) i) m
    g * x

// 2018/04 [1]: 140932
source |> get_shifts |> solve_by Array.sum |> References.show date 1

// 2018/04 [2]: 51232
source |> get_shifts |> solve_by Array.max |> References.show date 2
