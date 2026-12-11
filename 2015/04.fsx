#load @"../references.fsx"
let date = References.date __SOURCE_DIRECTORY__ __SOURCE_FILE__
let source = File.textFor date

let md5 = System.Security.Cryptography.MD5.Create()

let hash n =
    sprintf "%s%i" source n
    |> System.Text.Encoding.UTF8.GetBytes
    |> md5.ComputeHash
    |> System.BitConverter.ToString


// puzzle: 1
// answer: 282749
[| 0..10000000 |]
|> Seq.find (hash >> startsWith "00-00-0")
|> References.show date 1


// puzzle: 2
// answer: 9962624
[| 0..10000000 |]
|> Seq.find (hash >> startsWith "00-00-00")
|> References.show date 2
