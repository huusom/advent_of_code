#r "nuget: FSharp.Collections.ParallelSeq, 1.2.0"
#load "./Lib/String.fsx"
#load "./Lib/AOC.fsx"
#load "./Lib/File.fsx"
#load "./Lib/Regex.fsx"
#load "./Lib/Arith.fsx"
#load "./Lib/Pos.fsx"
#load "./Lib/Board.fsx"
#load "./Lib/Grid.fsx"
#load "./Lib/Graph.fsx"
#load "./Lib/Tree.fsx"

let date (dir: string) (file: string) =
    System.IO.Path.GetFileName dir |> int, System.IO.Path.GetFileNameWithoutExtension file |> int

let show (year, day) puzzle =
    printfn "%i/%02i [%i]: %A" year day puzzle

// Fetch the puzzle statement for a date as readable plain text.
let fetchPuzzle (year, day) =
    let html = AOC.getPuzzle year day

    let main =
        match Regex.tryMatch "(?s)<main>(.*?)</main>" html with
        | Some m -> m.Groups[1].Value
        | None -> html

    [ @"(?s)<script.*?</script>", ""
      @"(?s)<style.*?</style>", ""
      "<h2>", "\n## "
      "</h2>", "\n"
      "<h3>", "\n### "
      "</h3>", "\n"
      "<p>", "\n\n"
      "</p>", ""
      "<li>", "\n- "
      "</li>", ""
      "<em>", "*"
      "</em>", "*"
      "<code>", "`"
      "</code>", "`"
      "<[^>]+>", "" ]
    |> List.fold (fun text (p, r) -> Regex.replace p r text) main
    |> fun text ->
        [ "&quot;", "\""
          "&#39;", "'"
          "&lt;", "<"
          "&gt;", ">"
          "&nbsp;", " "
          "&amp;", "&" ]
        |> List.fold (fun (text: string) (a, b) -> text.Replace(a, b)) text
    |> Regex.replace "\n{3,}" "\n\n"
    |> trim

let inline unreachable arg = invalidOp (sprintf "unreachable: %A" arg) 

let inline debug arg = 
    printfn "%A" arg 
    arg 