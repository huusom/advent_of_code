#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date |> split ',' |> Seq.map int

let next (arr: int64 array) _ =
    [|
        arr[1]
        arr[2]
        arr[3]
        arr[4]
        arr[5]
        arr[6]
        arr[7] + arr[0]
        arr[8]
        arr[0]
    |]

let one_fish days timer =
    let timers = Array.zeroCreate 9
    timers[timer] <- 1L
    seq { 1 .. days } |> Seq.fold next timers |> Array.sum

let all_fishies days timers =
    let memoize = Array.init (1 + Seq.max timers) (one_fish days)
    timers |> Seq.map (Array.get memoize) |> Seq.sum

// sanity: worked example
let fishes = "3,4,3,1,2" |> split ',' |> Seq.map int

for (days, count) in [ 18, 26L; 80, 5934L; 256, 26984457539L ] do
    if fishes |> all_fishies days <> count then failwithf "sample %i" days

// 2021/06 [1]: 351092L
source |> all_fishies 80 |> References.show date 1

// 2021/06 [2]: 1595330616005L
source |> all_fishies 256 |> References.show date 2
