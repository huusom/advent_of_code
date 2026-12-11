module AOC

let session = System.Environment.GetEnvironmentVariable "AOC_SESSION_TOKEN"
let cookie = System.Net.Cookie("session", session, "/", ".adventofcode.com")

let container = System.Net.CookieContainer()
container.Add cookie

let handler = new System.Net.Http.HttpClientHandler(CookieContainer = container)

let client = new System.Net.Http.HttpClient(handler)

client.DefaultRequestHeaders.TryAddWithoutValidation(
    "User-Agent",
    [ "https://github.com/huusom/advent_of_code by huusom@huusom.org" ]
)

let getString year day =
    sprintf "https://adventofcode.com/%i/day/%i/input" year day
    |> client.GetStringAsync
    |> Async.AwaitTask
    |> Async.RunSynchronously

let getPuzzle year day =
    sprintf "https://adventofcode.com/%i/day/%i" year day
    |> client.GetStringAsync
    |> Async.AwaitTask
    |> Async.RunSynchronously

let postString year day level answer =
    let uri = sprintf "https://adventofcode.com/%i/day/%i/answer" year day

    let content =
        new System.Net.Http.FormUrlEncodedContent(dict [ "level", level.ToString(); "answer", answer ])

    task {
        let! r = client.PostAsync(uri, content)
        return! r.Content.ReadAsStringAsync System.Threading.CancellationToken.None
    }
    |> Async.AwaitTask
    |> Async.RunSynchronously

