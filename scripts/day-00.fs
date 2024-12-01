System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__

let template = 
    @"module AdventOfCode.``{year}``.``{day}``

#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#load ""../Lib/references.fsx""
#time
#endif

open FsUnit.Xunit
open Xunit
open AdventOfCode.Lib

let source = File.load {day}

type Test(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact()>]
    let ``puzzle 1 is correct`` () = Assert.Fail ""Not solved yet!""

    [<Fact()>]
    let ``puzzle 2 is correct`` () = Assert.Fail ""Not solved yet!""
"

let year="2018"

for d in 1..25 do 
    let day = sprintf "%02i" d
    let text = template.Replace("{year}", year).Replace("{day}", day)
    let path = sprintf "../%s/day-%s.fs" year day 
    if not(System.IO.File.Exists path) then 
        System.IO.File.WriteAllText(path, text)
