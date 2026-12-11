#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

let solveWith lookup pattern input =
    let sum line =
        let a =
            Map.tryFind (System.Text.RegularExpressions.Regex.Match(line, pattern).Value) lookup
            |> Option.defaultValue 0

        let b =
            Map.tryFind
                (System.Text.RegularExpressions.Regex.Match(
                    line,
                    pattern,
                    System.Text.RegularExpressions.RegexOptions.RightToLeft
                )
                    .Value)
                lookup
            |> Option.defaultValue 0

        a * 10 + b

    input |> Seq.sumBy sum

let createLookup items lookup =
    items
    |> Seq.mapi (fun i n -> string n, i + 1)
    |> Seq.fold (fun m (k, v) -> Map.add k v m) lookup

// sanity: example
let ex1 = [ "1abc2"; "pqr3stu8vwx"; "a1b2c3d4e5f"; "treb7uchet" ]

if solveWith (createLookup [ 1..9 ] Map.empty) @"\d" ex1 <> 142 then
    failwith "example p1 wrong"

// 2023/01 [1]: 53974
source |> solveWith (createLookup [ 1..9 ] Map.empty) @"\d" |> References.show date 1

let numbers = [ "one"; "two"; "three"; "four"; "five"; "six"; "seven"; "eight"; "nine" ]

let lookup2 =
    Map.empty |> createLookup numbers |> createLookup [ 1..9 ]

let pattern2 = numbers |> String.concat "|" |> (+) @"\d|"

// sanity: example p2
let ex2 =
    [ "two1nine"
      "eightwothree"
      "abcone2threexyz"
      "xtwone3four"
      "4nineeightseven2"
      "zoneight234"
      "7pqrstsixteen" ]

if solveWith lookup2 pattern2 ex2 <> 281 then
    failwith "example p2 wrong"

// 2023/01 [2]: 52840
source |> solveWith lookup2 pattern2 |> References.show date 2
