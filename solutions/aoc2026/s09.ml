open Utils
include Solution.Default
module G = Grid.BytesGrid
open Syntax

type g = { grid : G.t; mutable free : Grid.position list  }
let read_input () = 
  let grid = G.read () in
  let g = { grid; free = [] } in
  G.iter (fun pos c -> if c = '.' then g.free <- pos :: g.free) grid;
  g


let pp_grid fmt =
  G.iter_lines Format.(fprintf fmt "%a\n" pp_print_bytes)

(* encoding : up left down right *)
let up = 0b1000
let left = 0b0100
let down = 0b0010
let right = 0b0001

let dir = function 
  | 'F' -> 0b0011
  | 'J' -> 0b1100
  | '7' -> 0b0110
  | 'L' -> 0b1001
  | '|' -> 0b1010
  | '-' -> 0b0101
  | '#' -> 0b0000
  | _ -> assert false

let ( &~) c d = c <> '.' && (dir c land d) = 0
let ( &= ) c d = c <> '.' && (dir c land d) <> 0 

let all = [ 'F' ; 'J' ; '7' ; 'L' ; '|' ; '-' ]
(*  .
    . .
    .
*)
let incompatible u d l r = function
  | 'F' -> d &~ up || r &~ left || l &= right || u &= down || (r = '7' && d = 'L')
  | 'J' -> u &~ down || l &~ right || r &= left || d &= up || (l = 'L' && u = '7')
  | '7' -> d &~ up || l &~ right || u &= down || r &= left || (l = 'F' && d = 'J')
  | 'L' -> u &~ down || r &~ left || d &= up || l &= right || (r = 'J' && u = 'F')
  | '|' -> u &~ down || d &~ up || l&= right || r &= left
  | '-' -> l &~ right || r &~ left || u &= down || d &= up
  | _ -> assert false

let memo = ~%[]
let valid_pos u d l r =
  let i = Char.code u lor (Char.code d lsl 8) lor (Char.code l lsl 16) lor (Char.code r lsl 24) in
  match memo.%?{i} with
    Some l -> l
  | None -> 
    let l = List.filter (fun c -> not (incompatible u d l r c)) all in
    memo.%{i} <- l; l

let (.%()) g p = if G.inside g p then g.G.!(p) else '#'

let fill g added =
  let open Grid in
  let count = ref 0 in
  g.free <-
    g.free |> List.fold_left (fun acc pos ->
        let u = g.grid.%(pos +! north) in
        let d = g.grid.%(pos +! south) in
        let l = g.grid.%(pos +! west) in
        let r = g.grid.%(pos +! east) in
        let rem = valid_pos u d l r in
        match rem with
        | [ c' ] -> 
          g.grid.G.!(pos) <- c';added := pos :: !added;
          incr count; acc
        | _ -> pos::acc) [];
  !count

let saturate g =
  let added = ref [] in
  while  fill g added <> 0 do () done;
  !added

let tile_score = function 
    '|' -> 2 
  |'-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | _ -> 0

let score g = 
  let total = ref 0 in
  G.iter (fun (row, col) c ->
      total := !total + (tile_score c) * (1 + col + 1000 * row)
    ) g;
  !total


let solve_part1 () =
  let g = read_input () in
  let _ : _ list = saturate g in
  let n = score g.grid in 
  Solution.result "%d" n

let animate = add_mode "animate"
let pp_cell fmt (grid, marked, bt_table) (i,j) move =
  if move then Ansi.(printf "%a%!" move_cursor (j+1, 1 + i*3));
  let c = grid.G.!(i,j) in
  let m = marked.G.!(i,j) in
  let s = match c with 
      '#' -> "▒▒▒"
    | '.' -> "···"
    | 'L' -> " ┗━"
    | '7' -> "━┓ "
    | 'J' -> "━┛ "
    | 'F' -> " ┏━"
    | '-' -> "━━━"
    | '|' -> " ┃ "
    | _ -> assert false
  in
  let col = if bt_table %? (i,j) then Ansi.red else 
    if m = 'X' then Ansi.cyan else 
    if c = '#' then Ansi.magenta else Ansi.white
  in
  Ansi.(printf "%a%s%a%!" bfg col s clear color)

let pp_grid2 fmt ((grid,_,_) as g) =
  for j = 0 to G.height grid - 1 do
    for i = 0 to G.width grid - 1 do
      pp_cell fmt g (i,j) false;
    done;
    Ansi.printf "\n%!";
  done

exception Found of G.t

let next_dir c dir =
  let open Grid in
  match c with
    '-' | '|' -> dir
  | 'F' -> if dir = west then south else east
  | 'L' -> if dir = west then north else east
  | '7' -> if dir = east then south else west
  | 'J' -> if dir = east then north else west
  | _ -> assert false

let dirs = Grid.[(north, up, down); (south, down, up); (west, left, right); (east, right, left)]
let compatible c d = c = '.' || (dir c land d <> 0)

let reachable_from remaining g marked pos dir lpos =
  let open Grid in
  let grid = g.grid in
  let visited = Hashtbl.create 64 in
  let targets = ~%[] in
  let rec loop pos dir =
    if not (marked.G.!(pos) = 'X' || visited %? pos) then begin
      Hashtbl.remove targets pos;
      if Hashtbl.length targets = 0 then () 
      else
        let () = visited.%{pos} <- () in
        let c = grid.G.!(pos) in
        if c <> '.' then
          let ndir = next_dir c dir in
          let pos' = Grid.(pos +! ndir) in
          loop pos' ndir 
        else
          dirs |> List.iter (fun (dir', self, opp) ->
              let pos' = pos +! dir' in
              let c' = grid.%(pos') in
              if compatible c self && compatible c' opp then
                loop pos' dir') 
    end
  in
  (pos::lpos) |> List.iter (fun p ->
      G.iter4 (fun p' c _ -> 
          if c <> 'X' && grid.G.!(p') <> '#' then targets.%{p'} <- ();
        ) marked p;
      if marked.G.!(p) <> 'X' && grid.G.!(p) <> '#' then targets.%{p} <- ();
    );
  loop pos dir;
  Hashtbl.length targets = 0

let alt = ref 0
let complete_loop g =
  let anim = animate () in
  let bt_table = ~%[] in
  let num_cells = ref 0 in
  let marked = G.copy g.grid in
  G.iter (fun pos c ->
      if c != '#' then (incr num_cells;
                        marked.G.!(pos) <- ' ')) g.grid;
  let mark pos = marked.G.!(pos) <- 'X' in
  let unmark pos = marked.G.!(pos) <- ' ' in
  let is_marked pos = marked.G.!(pos) = 'X' in
  let open Grid in
  let rec loop g n pos dir =
    if n = 0 then raise (Found g.grid);
    if not (is_marked pos) then begin
      let c = g.grid.G.!(pos) in
      if anim then 
        pp_cell Format.std_formatter (g.grid, marked, bt_table) pos true;
      if c <> '.' then begin
        mark pos; 
        if anim then 
          pp_cell Format.std_formatter (g.grid, marked, bt_table) pos true;
        traverse g n pos c dir; unmark pos;

      end else
        let u = g.grid.%(pos +! north) in
        let d = g.grid.%(pos +! south) in
        let l = g.grid.%(pos +! west) in
        let r = g.grid.%(pos +! east) in
        let dirs = valid_pos u d l r in
        match dirs with
          [] -> ()
        | _ -> if anim then bt_table.%{pos} <- ();
          dirs |> List.iter (fun c ->
              g.grid.G.!(pos) <- c;
              let added = saturate g in
              if added = [] || reachable_from n g marked pos dir added then begin
                mark pos; 
                if anim then 
                  pp_cell Format.std_formatter (g.grid, marked, bt_table) pos true;
                traverse g n pos c dir; unmark pos;
              end;
              List.iter (fun pos -> g.grid.G.!(pos) <- '.'; g.free <- pos :: g.free) added);
          g.grid.G.!(pos) <- '.';
          if anim then begin 
            Hashtbl.remove bt_table pos;
            if anim then begin
              if !alt = 0 then Ansi.(printf "%a%!%a\n%!" move_cursor (1,1) pp_grid2 (g.grid,marked,bt_table));
              alt := (!alt + 1) land 3;
            end
          end
    end
  and traverse g n pos c dir =
    let ndir = next_dir c dir in
    let npos = pos +! ndir in
    loop g (n-1) npos ndir;
  in
  try
    if anim then (Ansi.(printf "%a%!%a\n%!" move_cursor (1,1) pp_grid2 (g.grid,marked,bt_table));
                  Unix.sleepf 3.0);
    saturate g |> ignore;
    if anim then (Ansi.(printf "%a%!%a\n%!" move_cursor (1,1) pp_grid2 (g.grid,marked,bt_table));
                  Unix.sleepf 3.0);
    loop g !num_cells (0,0) north; (* upper left has to be F after saturate *)
    failwith "No solution found"
  with Found g -> 
    if anim then Ansi.(printf "%a%!%a\n%!" move_cursor (1,1) pp_grid2 (g,marked,bt_table));
    score g

let solve_part2 () =
  let g = read_input () in
  let n = complete_loop g in
  Solution.result "%d" n