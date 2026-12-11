#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

open Regex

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
    | "$ ls" -> fs
    | Rx @"cd (.+)" [ d ] -> cd fs d
    | Rx @"dir (\w+)" [ d ] -> addDir fs d
    | Rx @"(\d+) (.+)" [ sz; nm ] -> addFile fs (int sz) nm
    | x -> References.unreachable x

let calc_sizes fs =
    let keys = Map.keys fs.Map
    let sum key = Map.find key fs.Map |> List.sumBy snd
    let path = List.rev >> String.concat "/" >> (+) "/"

    let cache =
        keys
        |> Seq.map (fun k -> path k, sum k)
        |> Seq.toList

    let sz (p: string) =
        cache |> List.sumBy (fun (k, v) -> if k.StartsWith p then v else 0)

    cache |> List.map (fun (k, _) -> k, sz k)

// sanity: example
let ex =
    """$ cd /
$ ls
dir a
14848514 b.txt
8504156 c.dat
dir d
$ cd a
$ ls
dir e
29116 f
2557 g
62596 h.lst
$ cd e
$ ls
584 i
$ cd ..
$ cd ..
$ cd d
$ ls
4060174 j
8033020 d.log
5626152 d.ext
7214296 k""".Split('\n')

let exSizes = ex |> Seq.fold insert empty |> calc_sizes

if
    exSizes
    |> List.map snd
    |> List.filter (fun s -> s <= 100000)
    |> List.sum
    <> 95437
then
    failwith "example p1 wrong"

// 2022/07 [1]: 1642503
source
|> Seq.fold insert empty
|> calc_sizes
|> List.map snd
|> List.filter (fun sz -> sz <= 100000)
|> List.sum
|> References.show date 1

// 2022/07 [2]: 6999588
let sizes = source |> Seq.fold insert empty |> calc_sizes

let target =
    30000000 - (70000000 - (List.find (fun (p, _) -> p = "/") sizes |> snd))

sizes
|> List.map snd
|> List.filter (fun sz -> sz >= target)
|> List.sort
|> List.head
|> References.show date 2
