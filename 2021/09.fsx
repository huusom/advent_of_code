#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date |> array2D |> Array2D.map (string >> int)

let product_of_high_basins input =
    let h = Array2D.length1 input
    let w = Array2D.length2 input
    let deltas = Pos.dirs4

    let get (x, y) =
        if x < w && x >= 0 && y < h && y >= 0 then
            Some input[y, x]
        else
            None

    let is_low_point (x, y) =
        match get (x, y) with
        | None -> false
        | Some v ->
            deltas
            |> List.choose (fun (dx, dy) -> get (x + dx, y + dy))
            |> List.forall (fun h' -> h' > v)

    let get_higher (x, y) =
        match get (x, y) with
        | None -> []
        | Some v ->
            deltas
            |> List.map (fun (dx, dy) -> x + dx, y + dy)
            |> List.filter (
                get
                >> function
                    | None -> false
                    | Some 9 -> false
                    | Some v' -> v < v'
            )

    let rec count_higher result current =
        match current with
        | [] -> List.distinct result |> List.length
        | hd :: tl when get hd = Some 9 -> count_higher result tl
        | hd :: tl -> count_higher (hd :: result) (List.append (get_higher hd) tl)

    [ for x in 0 .. w do
          for y in 0 .. h do
              x, y ]
    |> List.filter is_low_point
    |> List.map (List.singleton >> count_higher [])
    |> List.sortDescending
    |> List.take 3
    |> List.reduce (*)

let sum_of_low_points input =
    let h = Array2D.length1 input
    let w = Array2D.length2 input
    let low_deltas = Pos.dirs4

    let get (x, y) =
        if x < w && x >= 0 && y < h && y >= 0 then
            Some input[y, x]
        else
            None

    let is_low_point (x, y) =
        match get (x, y) with
        | None -> false
        | Some v ->
            low_deltas
            |> List.choose (fun (dx, dy) -> get (x + dx, y + dy))
            |> List.forall (fun h' -> h' > v)

    seq {
        for x in 0 .. w do
            for y in 0 .. h do
                x, y
    }
    |> Seq.filter is_low_point
    |> Seq.choose get
    |> Seq.sumBy ((+) 1)

// 2021/09 [1]: 452
sum_of_low_points source |> References.show date 1

// 2021/09 [2]: 1263735
product_of_high_basins source |> References.show date 2
