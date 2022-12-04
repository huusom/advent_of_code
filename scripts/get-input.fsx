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

let toUrl year day =
    sprintf "https://adventofcode.com/%i/day/%i/input" year day

let year = System.DateTime.Now.Year
let day = System.DateTime.Now.Day

toUrl year day |> getString client
