open Utils

include Solution.Default
let compare_pair (x1,y1) (x2, y2) = 
  let c = Int.compare x1 x2 in if c <> 0 then c else Int.compare y1 y2 
module Cmap = Map.Make(struct type t = Grid.position
    let compare = compare_pair

  end)

let read_input () =
  Iter.In.line () |> ignore;
  Iter.In.line () |> ignore;
  let max_x = ref min_int in
  let max_y = ref min_int in
  let void = ref (-1, -1) in
  let t = ref Cmap.empty in 
  Iter.(In.lscan "/dev/grid/node-x%d-y%d %dT %dT %dT %d%%"
        |> iter  (fun A.[x; y; total; used; _avail; _usep] -> 
            t := Cmap.add (x, y) (used, total) !t;
            if used = 0 then (assert (!void = (-1,-1)); void := (x, y));
            max_x := max !max_x x;
            max_y := max !max_y y;
          ));
  !t,!max_x + 1,!max_y + 1, !void

let viable g =
  let count = ref 0 in
  g |> Cmap.iter (fun (x1, y1) (used1, total1) ->
      if used1 <> 0 then
        g |> Cmap.iter (fun (x2, y2) (used2, total2) ->
            if used1 <= (total2-used2) && (x1 <> x2 || y1 <> y2)  then
              incr count
          )
    );
  !count

let solve_part1 () =
  let g, width, height, empty = read_input () in
  let n = viable g in
  Solution.result "%d" n

let dist (x1, y1) (x2, y2) =
  abs (x1 - x2) + abs (y1 - y2)
let shortest_path_opt map width height empty =
  (* By plotting the grid, we see there is a wall between the 
     initial empty space and the data, with a hole on the far left.
     A shorter version is:
     ..................D
     ...................
     .##################
     ...................
     ......... .........
     ...................

     We also remark that everything but the # is viable, that is we can move
     the hole anywhere (except on #) and we can move D anywhere except on #
     So the total distance is :
     - the manathan distance to go from the intial empty cell to the hole in the wall
       ..................D
       ...................
       _##################
       .x.................
       .xxxxxxxxx.........
       ...................

     - the manathan distance to bring the hole to D
       .................xD
       xxxxxxxxxxxxxxxxxx.
       x##################
       ...................
       ...................
       ...................

     - the (width - 2) x 5 (it takes 5 moves to advance
       D one square to the left and have the hole behind
       it again).
       ....D_  ....D.  ....D.  ....D.  ..._D. ...D_.
       ......  ....._  ...._.  ..._..  ...... ...... 
  *)
  let hole = (0, 3) in (* looked at the map *)
  let d1 = dist hole empty in
  let d2 = dist hole (width-1, 0) in
  let d3 = 5 * (width-2) in
  d1 + d2 + d3
let solve_part2 () =
  let map, width, height, empty = read_input () in
  let n = shortest_path_opt map width height empty in
  Solution.result "%d" n

