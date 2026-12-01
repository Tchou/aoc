open Utils
open Syntax

include Solution.Default


let apply_fold_y grid n =
  let ngrid = ~%[] in
  Hashtbl.iter (fun (x, y) () ->
      let y = if y <= n then y else 2*n - y in
      ngrid.%{x, y} <- ())
    grid;
  ngrid

let apply_fold_x grid n =
  let ngrid = ~%[] in
  Hashtbl.iter (fun (x, y) () ->
      let x = if x <= n then x else 2*n - x in
      ngrid.%{x, y} <- ())
    grid;
  ngrid

let read_points () =
  let grid = ~%[] in
  Iter.(In.fields ~stop:String.is_empty ',' 
        |> iter (function
              [sx; sy] ->
              grid.%{int_of_string sx, int_of_string sy} <- ()
            | _ -> assert false));
  grid
let read_instructions () =
  Iter.(In.scan "fold along %[^=]=%d" (fun s n ->
      (if s = "x" then `X n else `Y n))
     |> to_list)

let dump_grid grid =
  let max_x, max_y =
    Hashtbl.fold (fun (x, y) () (mx, my) ->
        (max mx x, max my y)) grid (0, 0)
  in
  for y = 0 to max_y do
    for x = 0 to max_x do
      if grid %? (x, y) then
        Ansi.(Solution.result "%a\u{2588}%a" bbg green clear color)
      else
        Solution.result " "
    done;
    Solution.result "\n%!"
  done
let solve_part1 () =
  let grid = read_points () in
  let ngrid =
    match read_instructions () with
      `X n :: _ -> apply_fold_x grid n
    | `Y n :: _ -> apply_fold_y grid n
    | _ -> grid
  in
  Solution.result "%d" (Hashtbl.length ngrid)
let solve_part2 () =
  let grid = read_points () in
  let instrs = read_instructions () in
  let ngrid = List.fold_left (fun grid ->
      function `X n -> apply_fold_x grid n
             | `Y n -> apply_fold_y grid n) grid instrs
  in
  dump_grid ngrid
