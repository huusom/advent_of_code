#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open System.Collections.Generic

let value (index: int) (m: System.Text.RegularExpressions.Match) =
    m.Groups.Item(index).Value

let parse line =
    let h :: tl =
        System.Text.RegularExpressions.Regex.Matches(line, "(\d+) (\w+)")
        |> Seq.cast<System.Text.RegularExpressions.Match>
        |> Seq.map (fun m -> (value 2 m), (value 1 m |> int64))
        |> Seq.rev
        |> Seq.toList

    h, (List.rev tl)

let divrem (a: int64) b =
    match System.Math.DivRem(a, b) with
    | r', 0L -> r', 0L
    | r', s' -> r' + 1L, (b - s')

let find rules name = rules |> List.find (fst >> fst >> ((=) name))

let tryGetValue (inventory: Dictionary<string, int64>) = inventory.TryGetValue

let put inventory name amount =
    match tryGetValue inventory name with
    | (false, _) -> inventory.Add(name, amount)
    | (true, i) -> inventory.[name] <- i + amount

let pull inventory name amount =
    match tryGetValue inventory name with
    | (false, _) -> amount
    | (true, i) ->
        let a = min i amount
        inventory.[name] <- i - a
        amount - a

let rec produce rules inventory =
    function
    | [] -> tryGetValue inventory "ORE" |> snd
    | ("ORE", amount) :: xl ->
        put inventory "ORE" amount
        produce rules inventory xl
    | (name, amount) :: xl ->
        let ((_, batch), bl) = find rules name
        let r, s = divrem (pull inventory name amount) batch
        put inventory name s

        bl
        |> List.map (fun (a, b) -> a, b * r)
        |> List.append xl
        |> produce rules inventory

let solve_1 rules =
    let inventory = Dictionary<string, int64>()
    produce rules inventory [ ("FUEL", 1L) ]

let solve_2 rules =
    let produce' fuel = produce rules (Dictionary<string, int64>()) [ ("FUEL", fuel) ]
    let target = 1000000000000L

    let rec boundSeek initial result =
        let fuel = List.length result + 1 |> int64 |> (*) initial
        let ore = produce' fuel

        if ore < target then
            boundSeek initial (fuel :: result)
        else
            fuel :: result

    // largest fuel whose ore cost stays <= target
    let rec newtonSeek lower upper =
        if upper - lower <= 1L then lower
        else
            let next = lower + (upper - lower) / 2L
            let ore = produce' next
            if ore > target then newtonSeek lower next
            else newtonSeek next upper

    let l, u =
        match boundSeek (target / 1920219L) [] with
        | u :: l :: _ -> l, u
        | [ u ] -> 0L, u
        | [] -> failwith "boundSeek failed"

    newtonSeek l u

let rules = source |> Seq.map parse |> Seq.toList

// 2019/14 [1]: ORE for 1 FUEL
solve_1 rules |> References.show date 1

// 2019/14 [2]: FUEL for 1e12 ORE
solve_2 rules |> References.show date 2
