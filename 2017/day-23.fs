module AdventOfCode.``2017``.``23``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load "../Lib/references.fsx"
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load 23

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact()>]
    let ``puzzle 1 is correct`` () = Assert.Fail "Not solved yet!"

    [<Fact()>]
    let ``puzzle 2 is correct`` () = Assert.Fail "Not solved yet!"
