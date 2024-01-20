module AdventOfCode.``2022``.``07``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"../Lib/references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 7

type fileSystem =
    { Path: string list
      Map: Map<string list, (string * int) list> }

let empty = { Path = List.empty; Map = Map.empty }

let addFile fs sz nm =
    let entries =
        match Map.tryFind fs.Path fs.Map with
        | None -> [ (nm, sz) ]
        | Some e -> (nm, sz) :: e

    let m = Map.add fs.Path entries fs.Map
    { fs with Map = m }

let addDir fs d =
    let p = d :: fs.Path

    match Map.tryFind p fs.Map with
    | None -> { fs with Map = Map.add p [] fs.Map }
    | Some _ -> fs

let cd fs =
    function
    | "/" -> { fs with Path = List.empty }
    | ".." -> { fs with Path = fs.Path.Tail }
    | d -> { fs with Path = d :: fs.Path }

let insert fs =
    function
    //| "$ cd /" -> { fs with Path = List.empty }
    | "$ ls" -> fs
    | Rx @"cd (.+)" [ d ] -> cd fs d
    | Rx @"dir (\w+)" [ d ] -> addDir fs d
    | Rx @"(\d+) (.+)" [ sz; nm ] -> addFile fs (int sz) nm
    | x -> huh x

let calc_sizes fs =
    let keys = Map.keys fs.Map

    let sum key = Map.find key fs.Map |> List.sumBy snd
    let path = List.rev >> String.concat "/" >> (+) "/"

    let cache =
        keys
        |> Seq.map (fun k -> (path k), (sum k))
        |> Seq.toList

    let sz (p: string) =
        cache
        |> List.sumBy (fun (k, v) -> if k.StartsWith p then v else 0)

    cache |> List.map (fun (k, v) -> k, (sz k))

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> Seq.fold insert empty
        |> calc_sizes
        |> List.map snd
        |> List.filter (fun sz -> sz <= 100000)
        |> List.sum
        |> should equal 1642503


    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        let sizes = source |> Seq.fold insert empty |> calc_sizes

        let target =
            30000000
            - (70000000
               - (List.find (fun (p, _) -> p = "/") sizes |> snd))

        sizes
        |> List.map snd
        |> List.filter (fun sz -> sz >= target)
        |> List.sort
        |> List.head
        |> should equal 6999588