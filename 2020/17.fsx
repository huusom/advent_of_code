#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.linesFor date

module Cube =
    let parse size input =
        input
        |> Seq.concat
        |> Seq.mapi (fun i c -> c, (i % size, i / size, 0))
        |> Seq.filter (fst >> (=) '#')
        |> Seq.map snd
        |> Set.ofSeq

    let range a b = [ (a - 1) .. (b + 1) ]

    let neighbors (x, y, z) cube =
        seq {
            for x' in range x x do
                for y' in range y y do
                    for z' in range z z do
                        if
                            Set.contains (x', y', z') cube
                            && (x, y, z) <> (x', y', z')
                        then
                            yield 1
        }
        |> Seq.sum

    let fold f (x, y, z) (x', y', z') = (f x x'), (f y y'), (f z z')
    let lower cube = Seq.reduce (fold min) cube
    let upper cube = Seq.reduce (fold max) cube

    let cycle cube =
        let x', y', z' = lower cube
        let x'', y'', z'' = upper cube

        seq {
            for x in range x' x'' do
                for y in range y' y'' do
                    for z in range z' z'' do
                        let p = (x, y, z)

                        let f =
                            match Set.contains p cube, neighbors p cube with
                            | true, 2
                            | true, 3
                            | false, 3 -> true
                            | _ -> false

                        if f then p
        }
        |> Set.ofSeq

module Hyper =
    let parse size input =
        input
        |> Seq.concat
        |> Seq.mapi (fun i c -> c, (i % size, i / size, 0, 0))
        |> Seq.filter (fst >> (=) '#')
        |> Seq.map snd
        |> Set.ofSeq

    let range a b = [ (a - 1) .. (b + 1) ]

    let neighbors (x, y, z, w) cube =
        seq {
            for x' in range x x do
                for y' in range y y do
                    for z' in range z z do
                        for w' in range w w do
                            if
                                Set.contains (x', y', z', w') cube
                                && (x, y, z, w) <> (x', y', z', w')
                            then
                                yield 1
        }
        |> Seq.sum

    let fold f (x, y, z, w) (x', y', z', w') =
        (f x x'), (f y y'), (f z z'), (f w w')

    let lower cube = Seq.reduce (fold min) cube
    let upper cube = Seq.reduce (fold max) cube

    let cycle cube =
        let x', y', z', w' = lower cube
        let x'', y'', z'', w'' = upper cube

        seq {
            for x in range x' x'' do
                for y in range y' y'' do
                    for z in range z' z'' do
                        for w in range w' w'' do
                            let p = (x, y, z, w)

                            let f =
                                match Set.contains p cube, neighbors p cube with
                                | true, 2
                                | true, 3
                                | false, 3 -> true
                                | _ -> false

                            if f then p
        }
        |> Set.ofSeq

// sanity: sample from the puzzle statement
let sample = [ ".#."; "..#"; "###" ]

if
    sample
    |> Cube.parse 3
    |> fun c -> List.fold (fun c _ -> Cube.cycle c) c [ 1 .. 6 ]
    |> Set.count
    <> 112
then
    failwith "sample cube failed"

if
    sample
    |> Hyper.parse 3
    |> fun c -> List.fold (fun c _ -> Hyper.cycle c) c [ 1 .. 6 ]
    |> Set.count
    <> 848
then
    failwith "sample hyper failed"

// 2020/17 [1]: 276
source
|> Cube.parse 8
|> fun c -> List.fold (fun c _ -> Cube.cycle c) c [ 1 .. 6 ]
|> Set.count
|> References.show date 1

// 2020/17 [2]: (old test never ran this part; computing fresh)
source
|> Hyper.parse 8
|> fun c -> List.fold (fun c _ -> Hyper.cycle c) c [ 1 .. 6 ]
|> Set.count
|> References.show date 2
