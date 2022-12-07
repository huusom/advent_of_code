#if INTERACTIVE
System.Environment.CurrentDirectory <- __SOURCE_DIRECTORY__
#endif

let cookie =
    System.Net.Cookie("session", System.IO.File.ReadAllText @"..\cookie.txt", "/", ".adventofcode.com")

let cookieContainer = System.Net.CookieContainer()
cookieContainer.Add(cookie)

let client =
    new System.Net.Http.HttpClient(new System.Net.Http.HttpClientHandler(CookieContainer = cookieContainer))


let getString (client: System.Net.Http.HttpClient) (url: string) =
    client.GetStringAsync(url)
    |> Async.AwaitTask
    |> Async.RunSynchronously

let year = System.DateTime.Now.Year
let day = System.DateTime.Now.Day

let url = sprintf "https://adventofcode.com/%i/day/%i/input" year day
let path = sprintf @".\..\%i\inputs\%02i.txt" year day

let input = getString client url


System.IO.File.WriteAllText(path, input)
