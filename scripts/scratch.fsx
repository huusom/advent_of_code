#load "../Lib/Collections.fs"
open AdventOfCode.Lib.Collections

let grid = array2D [ 
    [ 1; 1; 1; 1; 1 ]
    [ 1; 9; 9; 9; 1 ]
    [ 1; 1; 1; 9; 1 ]
    [ 1; 9; 1; 1; 1 ]
    [ 1; 1; 1; 1; 1 ]
]

let start = (0, 0)
let goal = (4, 4)

grid
|> Graph.dijkstra (fun _ i -> i)
|> Graph.search start goal  

grid 
|> Graph.astar (fun _ i -> i)
|> Graph.search start goal

