module Pos

#load "Arith.fsx"

/// Vector arithmetic on integer positions (x, y).
/// These are plain `int * int` tuples — no wrapper type.

let add (x1, y1) (x2, y2) = x1 + x2, y1 + y2
let sub (x1, y1) (x2, y2) = x1 - x2, y1 - y2
let neg (x, y) = -x, -y
let scale k (x, y) = k * x, k * y

/// |dx| + |dy|
let manhattan (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

/// max(|dx|, |dy|) — king-move distance
let chebyshev (x1, y1) (x2, y2) = max (abs (x1 - x2)) (abs (y1 - y2))

let dot (x1, y1) (x2, y2) = x1 * x2 + y1 * y2
let cross (x1, y1) (x2, y2) = x1 * y2 - y1 * x2

/// 90 degrees clockwise (y axis points down, as in text grids)
let cw (x, y) = y, -x

/// 90 degrees counter-clockwise
let ccw (x, y) = -y, x

let mirrorX (x, y) = -x, y
let mirrorY (x, y) = x, -y

// unit steps (N is up, i.e. y-1)
let n, e, s, w = (0, -1), (1, 0), (0, 1), (-1, 0)

let dirs4 = [ n; e; s; w ]
let dirs8 = [ (-1, -1); n; (1, -1); w; e; (-1, 1); s; (1, 1) ]

/// Unit step from `from` towards `to` (sign of the difference).
let direction (from: int * int) (to': int * int) =
    let sign v =
        if v > 0 then 1
        elif v < 0 then -1
        else 0

    sign (fst to' - fst from), sign (snd to' - snd from)

/// Every lattice point on the segment from a to b, inclusive (gcd stepping).
let lineTo (a: int * int) (b: int * int) =
    let dx, dy = sub b a
    let steps = Arith.gcd (abs dx) (abs dy)

    if steps = 0 then
        [ a ]
    else
        let sx, sy = dx / steps, dy / steps
        List.init (steps + 1) (fun i -> add a (sx * i, sy * i))
