#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let stringify: seq<char> -> System.String = Seq.toArray >> System.String

let hash door i =
    sprintf "%s%i" door i
    |> System.Text.Encoding.UTF8.GetBytes
    |> System.Security.Cryptography.MD5.HashData
    |> System.Convert.ToHexString

let password1 input =
    Seq.initInfinite id
    |> Seq.map (hash input)
    |> Seq.filter (fun s -> s.StartsWith "00000")
    |> Seq.map (fun s -> s.[5])
    |> Seq.take 8
    |> stringify

let insert (s: char []) (i, c) =
    if s.[i] = '*' then s.[i] <- c
    s

let password2 input =
    Seq.initInfinite id
    |> Seq.map (hash input)
    |> Seq.filter (fun s -> s.StartsWith "00000" && s[5] >= '0' && s[5] <= '7')
    |> Seq.map (fun s -> ((int s[5]) - 48), s[6])
    |> Seq.take 15
    |> Seq.fold insert (Array.create 8 '*')
    |> stringify

// 2016/05 [1]: F97C354D
source |> password1 |> References.show date 1

// 2016/05 [2]: 863DDE27
source |> password2 |> References.show date 2
