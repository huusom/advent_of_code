module AdventOfCode.Lib.File

open System.Net
open System.IO

let download path day = 
    let cookie = Cookie("session", System.IO.File.ReadAllText @"../cookie.txt", "/", ".adventofcode.com")

    let cookieContainer = CookieContainer()
    cookieContainer.Add(cookie)

    let client =
        new Http.HttpClient(new Http.HttpClientHandler(CookieContainer = cookieContainer))


    let getString (client: Http.HttpClient) (url: string) =
        client.GetStringAsync(url)
        |> Async.AwaitTask
        |> Async.RunSynchronously

    let year = System.Environment.CurrentDirectory.Split Path.DirectorySeparatorChar |> Seq.last

    let url = sprintf "https://adventofcode.com/%s/day/%i/input" year day

    let input = getString client url

    File.WriteAllText(path, input)


let load (day: int) =
    sprintf @"inputs/%02i.txt" day  
    |> File.ReadAllLines
    |> Seq.cache

let loadWith parser day = load day |> Seq.map parser

let text (day: int) = 
    sprintf @"inputs/%02i.txt" day  
    |> File.ReadAllText
    |> fun s -> s.Trim()


