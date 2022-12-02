#r "nuget: FSharp.Data, 5.0.2"

System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
open FSharp.Data

let year = System.DateTime.Now.Year
let day = System.DateTime.Now.Day

let container = System.Net.CookieContainer()

container.Add(
    System.Net.Cookie(
        "session",
        System.IO.File.ReadAllText @"../cookie.txt", 
        "/",
        ".adventofcode.com"
    )
)

let input = Http.RequestString(
    sprintf "https://adventofcode.com/%i/day/%i/input" year day, 
    headers = [ ("User-Agent", "https://dev.azure.com/hinternet/Advent%20of%20Code by huusom@huusom.org")],
    cookieContainer = container)


System.IO.File.WriteAllText(
    sprintf "../%i/inputs/%02i.txt" year day,
    input
)



