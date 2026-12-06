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
        |> pairs ~sym:false ~self:false
        |> count_if (fun (x1, x2) ->
            let d = x2 - x1 in
            has_point tbl x1 (y + d) &&
            has_point tbl x2 (y + d)))

let count_squares tbl =
  Iter.(tbl
        |> items
        |> map (count_for_line tbl)
        |> sum int)

let solve_part1 () =
  let tbl = read_input () in
  let n = count_squares tbl in
  Solution.result "%d" n

(* row first *)
let all_points tbl =
  let points = ~%[] in
  Iter.(tbl 
        |> items
        |> iter (fun (y, cols) ->
            cols |> List.iter (fun x -> points.%{y, x} <- ())));
  points

let count_all_squares points =
  let cnt = ref 0 in 
  Iter.(points
        |> keys
        |> sort
        |> pairs ~self:false ~sym:false
        |> iter (fun (((y1, x1) as p1), ((y2, x2) as p2)) ->
            if x1 < x2 then (* this works because of the lex sort above *)
              let dx = x2 - x1 in
              let dy = y2 - y1 in
              let y3 = y1 + dx in
              let y4 = y2 + dx in
              let p3 = y3, x1 - dy in
              if points %? p3 then
                let p4 = y4, x2 - dy in
                if points %? p4 then incr cnt));
  !cnt
let solve_part2 () =
  let tbl = read_input () in
  let points = all_points tbl in
  let n = count_all_squares points in
  Solution.result "%d" n