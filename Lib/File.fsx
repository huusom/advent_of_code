module File

#load "AOC.fsx"
#load "String.fsx"

let target = "input"

let pathFor year day =
    let root = __SOURCE_DIRECTORY__

    [| root; ".."; (string) year; target; sprintf "%02i.txt" day |]
    |> System.IO.Path.Combine

let validate (year, day) =
    let path = pathFor year day

    if not (System.IO.Path.Exists path) then
        System.IO.Directory.CreateDirectory(System.IO.Path.GetDirectoryName path)
        |> ignore
        let input = AOC.getString year day
        System.IO.File.WriteAllText(path, input)

    path

let linesFor date =
    validate date |> System.IO.File.ReadAllLines |> Seq.cache

let textFor date =
    validate date |> System.IO.File.ReadAllText |> trim
