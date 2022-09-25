open System
open System.IO
open System.Net
open System.Net.Http

let cookie =
    Cookie(
        "session",
        "53616c7465645f5f7310ef346e307e3c16cef5722a08e8be2128b8474de2c954459c644684bfdab319927ad0e2bbc1fb72bdaaa56107b949045af21c5ec7b170",
        "/",
        ".adventofcode.com"
    )

let cookieContainer = CookieContainer()
cookieContainer.Add(cookie)

let client =
    new HttpClient(new HttpClientHandler(CookieContainer = cookieContainer))

let getString (client: HttpClient) (url:string) =
    client.GetStringAsync(url)
    |> Async.AwaitTask
    |> Async.RunSynchronously

let toUrl year day = sprintf "https://adventofcode.com/%i/day/%i/input" year day

toUrl 2016 2
|> getString client

    