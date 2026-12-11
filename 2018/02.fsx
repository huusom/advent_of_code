#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

// 2018/02 [1]: 4920
let counts =
    source
    |> Seq.map (Seq.countBy id >> Seq.map snd >> Set.ofSeq)
    |> List.ofSeq

let find n = counts |> Seq.filter (Set.contains n) |> Seq.length

(find 2) * (find 3) |> References.show date 1

// 2018/02 [2]: fonbwmjquwtapeyzikghtvdxl
let ids = source |> Seq.map (Seq.map id >> List.ofSeq) |> List.ofSeq

seq {
    for a in ids do
        for b in ids do
            let zip = List.zip a b
            let s = List.sumBy (fun (a', b') -> if a' = b' then 0 else 1) zip

            if s = 1 then
                yield
                    zip
                    |> List.filter (fun x -> fst x = snd x)
                    |> List.map fst
                    |> toString
}
|> Seq.head
|> References.show date 2
