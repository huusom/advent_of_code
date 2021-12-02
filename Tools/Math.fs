module AdventOfCode.Tools.Math

let distrib e L =
    let rec aux pre post =
        seq {
            match post with
            | [] -> yield (L @ [ e ])
            | h :: t ->
                yield (List.rev pre @ [ e ] @ post)
                yield! aux (h :: pre) t
        }

    aux [] L

let rec perms =
    function
    | [] -> Seq.singleton []
    | h :: t -> Seq.collect (distrib h) (perms t)

let rec gcd =
    function
    | (a, 0) -> abs a
    | (a, b) -> gcd (b, (a % b))

let lcm a b = (a * b) / gcd (a, b)

let div a b = (a / b), (a % b)

let combinations lst =
    let rec comb accLst =
        function
        | h :: t ->
            let next =
                [ h ] :: List.map (fun el -> h :: el) accLst
                @ accLst

            comb next t
        | _ -> accLst

    comb [] lst

let rec combinationOfMax n l =
    match n, l with
    | 0, _ -> [ [] ]
    | _, [] -> []
    | k, (x :: xs) ->
        List.map ((@) [ x ]) (combinationOfMax (k - 1) xs)
        @ combinationOfMax k xs


module BaseN =
    let add r a b =
        let a' = Array.length a
        let b' = Array.length b

        let c =
            if a' > b' then
                Array.append (Array.create (a' - b') 0uy) b
                |> Array.map2 (+) a
            else
                Array.append (Array.create (b' - a') 0uy) a
                |> Array.map2 (+) b

        Array.mapFoldBack (fun v s -> ((v + s) % r), ((v + s) / r)) c 0uy
        |> fst

module Conway2D =
    type Board =
        { Adjencencies: (int * int) list [,]
          Step: int
          Width: int
          Height: int
          State: char [,] }

    let createAdjencencies w h =
        let initializer x y =
            seq {
                for i in -1 .. 1 do
                    for j in -1 .. 1 do
                        let x' = x + i |> min (w - 1) |> max 0
                        let y' = y + j |> min (h - 1) |> max 0
                        if (x', y') <> (x, y) then yield x', y'
            }
            |> Seq.distinct
            |> Seq.toList


        Array2D.init w h initializer

    let init state =
        let w = Array2D.length1 state
        let h = Array2D.length1 state

        { State = state
          Step = 0
          Width = w
          Height = h
          Adjencencies = createAdjencencies w h }

    let rule c i =
        match (c, i) with
        | ('#', 2)
        | ('#', 3)
        | ('.', 3) -> '#'
        | _ -> '.'

    let next game =
        let count x y t =
            Array2D.get game.Adjencencies x y
            |> Seq.filter (fun (x', y') -> t = Array2D.get game.State x' y')
            |> Seq.length

        let mapping x y t =
            let c = count x y '#'
            rule (Array2D.get game.State x y) c

        { game with Step = game.Step + 1; State = Array2D.mapi mapping game.State }

    let rec iter count cont game =
        if game.Step < count then
            game |> next |> cont |> iter count cont
        else
            game

    let count game =
        seq {
            let e = game.State.GetEnumerator()

            while e.MoveNext() do
                yield (System.Convert.ToChar e.Current)
        }
        |> Seq.countBy id

    let print game =
        printfn "%A" game.State
        printfn ""
        game
