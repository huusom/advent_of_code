let splitWhen predicate list =
    let folder state t =
        if predicate t then
            [] :: state
        else
            (t :: state.Head) :: state.Tail

    list 
    |> List.fold folder [ [] ] 
    |> List.map List.rev
    |> List.rev

splitWhen ((=) " ") ["abceadfapaq"; "asdqwedasca"; " "; "asdasqyhgahfgasdsadasda"]
splitWhen ((=) " ") [ ]
splitWhen ((=) " ") [ "abc" ]
splitWhen ((=) "x") ["abceadfapaq"; "asdqwedasca"; " "; "asdasqyhgahfgasdsadasda"]



