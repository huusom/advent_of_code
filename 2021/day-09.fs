module AdventOfCode.``2021``.``09``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load @"..\Tools\references.fsx"
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Tools

let source = File.load 9

let product_of_high_basins input =
    let h = Array2D.length1 input
    let w = Array2D.length2 input

    let deltas = [ (-1, 0); (0, -1); (1, 0); (0, 1) ]

    let get (x, y) =
        if (x < w) && (x >= 0) && (y < h) && (y >= 0) then
            Some(input.[y, x])
        else
            None

    let is_low_point (x, y) =
        match get (x, y) with
        | None -> false
        | Some v ->
            deltas
            |> List.choose (fun (dx, dy) -> get ((x + dx), (y + dy)))
            |> List.forall (fun h' -> h' > v)

    let get_higher (x, y) =
        match get (x, y) with
        | None -> []
        | Some v ->
            deltas
            |> List.map (fun (dx, dy) -> (x + dx), (y + dy))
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
        | hd :: tl when (get hd) = Some 9 -> count_higher result tl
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

    let low_deltas = [ (-1, 0); (0, -1); (1, 0); (0, 1) ]

    let get (x, y) =
        if (x < w) && (x >= 0) && (y < h) && (y >= 0) then
            Some(input.[y, x])
        else
            None

    let is_low_point (x, y) =
        match get (x, y) with
        | None -> false
        | Some v ->
            low_deltas
            |> List.choose (fun (dx, dy) -> get ((x + dx), (y + dy)))
            |> List.forall (fun h' -> h' > v)


    seq {
        for x in 0 .. w do
            for y in 0 .. h do
                x, y
    }
    |> Seq.filter is_low_point
    |> Seq.choose get
    |> Seq.sumBy ((+) 1)



type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Literal>]
    let skip = ""

    [<Fact(Skip = skip)>]
    let ``have source file`` () = source |> should not' (be None)

    [<Fact(Skip = skip)>]
    let ``puzzle 1 is correct`` () =
        source
        |> array2D
        |> Array2D.map (string >> int)
        |> sum_of_low_points
        |> should equal 452

    [<Fact(Skip = skip)>]
    let ``puzzle 2 is correct`` () =
        source
        |> array2D
        |> Array2D.map (string >> int)
        |> product_of_high_basins
        |> should equal 1263735
