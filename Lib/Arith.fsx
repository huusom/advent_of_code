module Arith

/// Inserts the element `x` into every possible position of the list `xs`.
/// For example, `distribute 2 [1; 3]` yields the sequences
/// `[2; 1; 3]`, `[1; 2; 3]` and `[1; 3; 2]`.
let distribute x xs =
    let rec aux pre post =
        seq {
            match post with
            | [] -> yield (xs @ [ x ])
            | h :: t ->
                yield (List.rev pre @ [ x ] @ post)
                yield! aux (h :: pre) t
        }

    aux [] xs

/// All permutations of the given list.
/// The empty list yields a single empty permutation.
let rec permutations =
    function
    | [] -> Seq.singleton []
    | h :: t -> Seq.collect (distribute h) (permutations t)

/// Greatest common divisor, always non-negative.
let rec gcd a b = if b = 0 then abs a else gcd b (a % b)

/// Least common multiple (non-negative; `lcm 0 _ = 0`).
let lcm a b =
    if a = 0 || b = 0 then 0 else abs (a / gcd a b * b)

/// `gcd` for int64.
let rec gcd64 a b = if b = 0L then abs a else gcd64 b (a % b)

/// `lcm` for int64.
let lcm64 a b =
    if a = 0L || b = 0L then 0L else abs (a / gcd64 a b * b)

/// Integer division with remainder: returns `(q, r)` with `a = q*b + r`.
let div a b = (a / b, a % b)

/// The power set: every subset of `lst`, including the empty one.
let subsets lst =
    let rec comb acc =
        function
        | h :: t -> comb (List.map (fun el -> h :: el) acc @ acc) t
        | _ -> acc

    comb [ [] ] lst

/// All ways to choose exactly `n` elements from `l` (order doesn't matter).
/// Returns `[[]]` when `n = 0`, and `[]` if `l` has fewer than `n` elements.
let rec choose n l =
    match n, l with
    | 0, _ -> [ [] ]
    | _, [] -> []
    | k, (x :: xs) -> List.map ((@) [ x ]) (choose (k - 1) xs) @ choose k xs

/// All n-tuples over `xs` (repetitions allowed, order matters — `xs^n`).
let rec tuples (n: int) (xs: 'a list) : 'a list list =
    match n, xs with
    | 0, _ -> [ [] ]
    | _, [] -> []
    | _ ->
        let rest = tuples (n - 1) xs

        [
            for x in xs do
                for t in rest do
                    yield x :: t
        ]
