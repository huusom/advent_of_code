module AdventOfCode.``2019``.``07``

open FsUnit.Xunit
open Xunit
open AdventOfCode.``2019``.IntCode
open AdventOfCode.Tools

#if INTERACTIVE
#load @"..\Tools\references.fsx"
#load "IntCode.fs"

System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

let source = AdventOfCode.Tools.File.text 7

let run_amplifier prg i1 i0 =
    prg
    |> set_input [ i0; i1 ]
    |> run
    |> get_output
    |> List.head

let loop prg phases = Seq.fold (run_amplifier prg) 0 phases

let gen source phase =
    source
    |> parse
    |> set_input [ phase ]
    |> set_options { ProgramOptions.Default with HaltOnWrite = true }

let mapping phase amp =
    let n =
        { amp with input = amp.input @ [ phase ] } |> run

    if n.Halt then
        n, phase
    else
        let v = n.output |> List.head
        { n with output = [] }, v

let rec eval phase amplifiers =
    let a', p' = List.mapFold mapping phase amplifiers
    let e = List.last a'
    if e.Halt then p' else eval p' a'


type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Theory>]
    [<InlineData("3,15,3,16,1002,16,10,16,1,16,15,15,4,15,99,0,0", "4,3,2,1,0", 43210)>]
    [<InlineData("3,23,3,24,1002,24,10,24,1002,23,-1,23,101,5,23,23,1,24,23,23,4,23,99,0,0", "0,1,2,3,4", 54321)>]
    [<InlineData("3,31,3,32,1002,32,10,32,1001,31,-2,31,1007,31,0,33,1002,33,7,33,1,33,31,31,1,32,31,31,4,31,99,0,0,0",
                 "1,0,4,3,2",
                 65210)>]
    let ``puzzle 1 tests`` (source, phases, expected) =
        phases
        |> split ','
        |> Seq.map (int)
        |> loop (parse source)
        |> should equal expected


    [<Theory>]
    [<InlineData("3,26,1001,26,-4,26,3,27,1002,27,2,27,1,27,26,27,4,27,1001,28,-1,28,1005,28,6,99,0,0,5",
                 "9,8,7,6,5",
                 139629729)>]
    [<InlineData("3,52,1001,52,-5,52,3,53,1,52,56,54,1007,54,5,55,1005,55,26,1001,54,-5,54,1105,1,12,1,53,54,53,1008,54,0,55,1001,55,1,55,2,53,55,53,4,53,1001,56,-1,56,1005,56,6,99,0,0,0,0,10",
                 "9,7,8,5,6",
                 18216)>]
    let ``puzzle 2 tests`` (source, phases, expected) =
        phases
        |> split ','
        |> Seq.toList
        |> List.map (int >> gen source)
        |> eval 0
        |> should equal expected


    [<Fact>]
    let ``have source file`` () = source |> should not' (equal Seq.empty)

    [<Fact>]
    let ``puzzle 1`` () =
        let prg = AdventOfCode.Tools.File.text 7 |> parse

        [ 0; 1; 2; 3; 4 ]
        |> AdventOfCode.Tools.Math.perms
        |> Seq.map (loop prg)
        |> Seq.max
        |> should equal 844468

    [<Fact>]
    let ``puzzle 2`` () =
        let source = AdventOfCode.Tools.File.text 7  

        [ 5; 6; 7; 8; 9 ]
        |> AdventOfCode.Tools.Math.perms
        |> Seq.map (fun lst -> List.map (gen source) lst |> eval 0)
        |> Seq.max
        |> should equal 4215746

