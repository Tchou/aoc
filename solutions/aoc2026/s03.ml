open Utils
open Syntax
include Solution.Default
module G = Grid.StringGrid
let read_input () =
  let tbl = ~%[] in
  Iter.(In.lines () 
        |> iteri (fun j s ->
            s|> String.iteri (fun i c ->
                if c = '#' then 
                  tbl.%{j} <- i :: (tbl.%?{j} or [])
              )
          ));
  tbl
let has_point tbl x y =
  tbl %? y && List.mem x tbl.%{y}

let count_for_line tbl (y, cols) =
  Iter.(cols
        |> list
        |> pairs ~sym:false ~refl:false
        |> count_if (fun (x1, x2) ->
            let d = x2 - x1 in
            has_point tbl x1 (y + d) &&
            has_point tbl x2 (y + d)))

let count_squares tbl =
  Iter.(tbl
        |> items
        |> map (count_for_line tbl)
        |> sum int
       )

let solve_part1 () =
  let tbl = read_input () in
  let n = count_squares tbl in
  Solution.result "%d" n

let all_points tbl =
  let points = ~%[] in
  Iter.(tbl 
        |> items
        |> iter (fun (y, cols) ->
            cols |> List.iter (fun x ->  points.%{x, y} <- ())));
  points

(*
  ..1...  x1, y1
  .....2  x2, y2
  .3....
  ....4.

  dx = |x2 - x1|
  dy = |y2 - y1|
  x3 = x1 - dy, y1 + dx
  x4 = x2 - dy, y2 + dx

  Other conditions :
   - all points are distinct
   - diagonals have the same manathan distances (to discard losanges)
*)

let mdist (x1, y1) (x2, y2) =
  abs (x1 - x2) + abs (y1 - y2)
let count_all_squares points =
  let squares = ~%[] in
  let add p1 p2 p3 p4 =
    if mdist p2 p3 = mdist p1 p4 then
      let corners = List.sort_uniq compare [p1;p2;p3;p4] in
      if List.(compare_length_with corners 4 = 0 
               && for_all (Hashtbl.mem points) corners) then
        squares.%{corners} <- ()
  in
  Iter.(points
        |> keys
        |> sort ~compare:(fun (x1, y1) (x2, y2) ->
            let c = compare y1 y2 in if c = 0 then compare x1 x2 else c)
        |> pairs ~refl:false ~sym:false
        |> iter (fun (((x1, y1) as p1), ((x2, y2) as p2)) ->
            (* *)
            assert (y1 <= y2);
            let dx = abs (x1 - x2) in
            let dy = abs (y1 - y2) in
            let y3 = y1 + dx in
            let y4 = y2 + dx in
            let p3 = x1 - dy, y3 in
            let p4 = x2 - dy, y4 in
            add p1 p2 p3 p4
          ));
  Hashtbl.length squares

let solve_part2 () =
  let tbl = read_input () in
  let points = all_points tbl in
  let n = count_all_squares points in
  Solution.result "%d" n