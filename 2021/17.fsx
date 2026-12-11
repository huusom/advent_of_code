#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__

let target = [| 117; 164; -140; -89 |]

let in_target (x, y) =
    x >= target[0] && x <= target[1] && y <= target[3] && y >= target[2]

let step ((x, y), (dx, dy)) =
    let x' = x + dx
    let y' = y + dy

    if x' > target[1] || y' < target[2] then
        None
    else
        let dx' = max 0 (dx - 1)
        let dy' = dy - 1
        Some((x', y'), ((x', y'), (dx', dy')))

let calc d =
    let steps = Seq.unfold step ((0, 0), d)

    if Seq.exists in_target steps then
        Some(steps |> Seq.maxBy snd |> snd)
    else
        None

let candidates =
    seq {
        for dx in 2 .. 164 do
            for dy in -500 .. 500 do
                (dx, dy)
    }

// 2021/17 [1]: 9730
candidates |> Seq.choose calc |> Seq.max |> References.show date 1

// 2021/17 [2]: 4110
candidates |> Seq.choose calc |> Seq.length |> References.show date 2
