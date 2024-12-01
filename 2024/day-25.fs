module AdventOfCode.``2024``.``25``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 25

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact()>]
    let ``puzzle 1 is correct`` () = Assert.Fail "Not solved yet!"

    [<Fact()>]
    let ``puzzle 2 is correct`` () = Assert.Fail "Not solved yet!"
