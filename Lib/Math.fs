module AdventOfCode.Lib.Math

let distrib e L =
    let rec aux pre post =
        seq {
            match post with
            | [] -> yield (L @ [e])
            | h::t -> yield (List.rev pre @ [e] @ post)
                      yield! aux (h::pre) t
        }
    aux [] L

let rec perms = function
| [] -> Seq.singleton []
| h::t -> Seq.collect (distrib h) (perms t)

let combinations lst =
    let rec comb accLst =
        function
        | h::t ->
            let next = [h]::List.map (fun el -> h::el) accLst @ accLst
            comb next t
        | _ -> accLst
    comb [] lst

let rec gcd =
    function
    | (a, 0) -> abs a
    | (a, b) -> gcd (b, (a % b))

let lcm a b = (a * b) / gcd (a, b)

let div a b = (a / b), (a % b)

module BaseN =
    let add r a b =
        let a' = Array.length a
        let b' = Array.length b

        let c =
            if a' > b'
            then Array.append (Array.create (a' - b') 0uy) b |> Array.map2 (+) a
            else Array.append (Array.create (b' - a') 0uy) a |> Array.map2 (+) b

        Array.mapFoldBack (fun v s -> ((v + s) % r), ((v + s) / r)) c 0uy |> fst