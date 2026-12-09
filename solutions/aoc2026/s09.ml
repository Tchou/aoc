open Utils
include Solution.Default
module G = Grid.BytesGrid
open Syntax

let read_input () = G.read ()

let pp_grid fmt =
  G.iter_lines Format.(fprintf fmt "%a\n" pp_print_bytes)

let pp_grid2 fmt (grid, marked) =
  for i = 0 to G.height grid - 1 do
    for j = 0 to G.width grid - 1 do
      let c = grid.G.!(j,i) in
      let m = marked.G.!(j,i) in 
      if m = 'X' then Ansi.(printf "%a%c%a" bg cyan c clear color)
      else Ansi.printf "%c" c
    done;
    Ansi.printf "\n%!";
  done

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
  | '.' -> 0b0000
  | _ -> assert false

let undir = function 
    0b0011 -> 'F'
  | 0b1100 -> 'J'
  | 0b0110 -> '7'
  | 0b1001 -> 'L'
  | 0b1010 -> '|'
  | 0b0101 -> '-'
  | _ -> '.'
let ( &~) c d = c <> '.' && (dir c land d) = 0
let ( &= ) c d = c <> '.' && (dir c land d) <> 0 

let all = [ 'F' ; 'J' ; '7' ; 'L' ; '|' ; '-' ]

let incompatible u d l r = function
  | 'F' -> d &~ up || r &~ left || l &= right || u &= down 
  | 'J' -> u &~ down || l &~ right || r &= left || d &= up
  | '7' -> d &~ up || l &~ right || u &= down || r &= left
  | 'L' -> u &~ down || r &~ left || d &= up || l &= right
  | '|' -> u &~ down || d &~ up || l&= right || r &= left
  | '-' -> l &~ right || r &~ left || u &= down || d &= up
  | _ -> assert false
let mandatory u d l r = function
  | 'F' -> d &= up && r &= left 
  | 'J' -> u &= down && l &= right
  | '7' -> d &= up && l &= right
  | 'L' -> u &= down && r &= left
  | '|' -> u &= down && d &= up
  | '-' -> l &= right && r &= left
  | _ -> assert false
let compatible u d l r c = not (incompatible u d l r c)

let memo = ~%[]
let valid_pos u d l r =
  let i = Char.code u lor (Char.code d lsl 8) lor (Char.code l lsl 16) lor (Char.code r lsl 24) in
  match memo.%?{i} with
    Some l -> l
  | None -> 
    let l = List.filter (compatible u d l r) all in
    memo.%{i} <- l; l

let (.%()) g p = if G.inside g p then g.G.!(p) else '#'


let fill g =
  let open Grid in
  let changed = ref 0 in
  let added = ref [] in
  g |> G.iter (fun pos c ->
      if c = '.' then begin
        let p_up = pos +! north in
        let c_up = g.%(p_up) in
        let p_down = pos +! south in
        let c_down = g.%(p_down) in
        let p_left = pos +! west in
        let c_left = g.%(p_left) in
        let p_right = pos +! east in
        let c_right = g.%(p_right) in
        let rem = valid_pos c_up c_down c_left c_right in
        match rem with
          [ c' ] -> g.G.!(pos) <- c';added := pos :: !added; incr changed
        | _ -> ()
      end);
  !changed, !added

let staturate g =
  let added = ref [] in
  while let c, a = fill g in 
    added := a @ !added;
    c <> 0 do () done;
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
  let _ : _ list = staturate g in
  Format.printf "%a\n%!" pp_grid g;
  let n = score g in 
  Solution.result "%d" n

let fail (x, y) = failwith (Format.sprintf "UNEXPECTED DIR: %d,%d" x y)


let debug marked grid n (row, col) (i,j) (k,l) c bt =
  let open Ansi in
  printf "%a%a%!%a%!" hide_cursor () clear screen move_cursor (0,0);
  printf "STEP: %d, pos: %d, %d, dir:(%d,%d) to (%d, %d), %c\n%!"
    n row col i j k l c;
  printf "%a\n%!" pp_grid2 (grid,marked);
  printf "%a%!" move_cursor (col+2,row+1);
  printf "%a%a%c%a%!" fg (if bt then red else black) bg white c clear color
let stop = (0,0)

let has_cycle_at g n l =
  let marked = ~%[] in
  let safe = ~%[] in
  let open Grid in
  let rec loop pos n dir =
    if n = 0 then false else
    if safe %? pos then false
    else if marked %? pos then true
    else begin
      let c = g.G.!(pos) in
      if c = '.' then false
      else
        let () = marked.%{pos} <- () in
        let ndir = if c = '-' || c = '|' then dir
          else if c = 'F' then (if dir = west then south
                                else if dir = north then east else stop)
          else if c = 'L' then (if dir = west then north
                                else if dir = south then east else stop)
          else if c = '7' then (if dir = east then south
                                else if dir = north then west else stop)
          else if c = 'J' then (if dir = east then north
                                else if dir = south then west else stop)
          else assert false
        in
        if ndir = stop then false else
          let npos = pos +! ndir in
          loop npos (n-1) ndir
    end
  in
  let start pos dir = 
    if loop pos n dir then raise Exit;
    Hashtbl.iter (fun p () -> Hashtbl.replace safe p ()) marked;
    Hashtbl.clear marked;
  in
  try 
    Ansi.(printf "%a\n%!" move_cursor (16, 1));
    l |> List.iter (fun pos  ->
        if safe %? pos then () else
          match g.G.!(pos) with
            '-' -> start pos west
          | '|' -> start pos north
          | 'F' -> start pos north
          | 'L' -> start pos south
          | 'J' -> start pos south
          | '7' -> start pos north
          | _ -> ());
    false
  with Exit -> true


let complete_loop g =
  let retries = ref 0 in
  let num_cells = ref 0 in
  let marked = G.copy g in
  G.iter (fun pos c ->
      if c != '#' then (incr num_cells;
                        marked.G.!(pos) <- ' ')) g;
  let open Grid in
  let exception Found of G.t in
  let rec loop g n pos dir =
    if n < 2500 then Format.printf "%d\n%!" n;
    incr retries;
    if n = 0 then raise (Found g);
    let c = g.%(pos) in
    if c = '#' then ()
    else if marked.G.!(pos) = 'X' then ()
    else
      let () = marked.G.!(pos) <- 'X' in 
      let () =
        if c <> '.' then traverse g n pos c dir false
        else
          let u = g.%(pos +! north) in
          let d = g.%(pos +! south) in
          let l = g.%(pos +! west) in
          let r = g.%(pos +! east) in
          match valid_pos u d l r with
            [] -> () 
          | lst ->
            lst |> List.iter (fun c ->
                g.G.!(pos) <- c;
                let added = staturate g in
                if not (has_cycle_at g !num_cells added) then traverse  g n pos c dir true;
                List.iter (fun pos -> g.G.!(pos) <- '.') added;
              );
            g.G.!(pos) <- '.'
      in
      marked.G.!(pos) <- ' '
  and traverse g n pos c dir wait =
    let ndir = if c = '-' || c = '|' then dir
      else if c = 'F' then (if dir = west then south
                            else if dir = north then east else stop)
      else if c = 'L' then (if dir = west then north
                            else if dir = south then east else stop)
      else if c = '7' then (if dir = east then south
                            else if dir = north then west else stop)
      else if c = 'J' then (if dir = east then north
                            else if dir = south then west else stop)
      else assert false
    in
    if ndir = stop then () else
      let () = if false then (debug marked g n pos dir ndir c wait; Unix.sleepf (if wait then 1.0 else 0.1)) in
      let npos = pos +! ndir in
      loop g (n-1) npos ndir
  in
  try
    ignore (staturate g);
    loop g !num_cells (0,0) west; (* upper left has to be F after saturate *)
    failwith "No solution found"
  with Found g -> 
    Format.printf "RETRIES:%d\n%!" !retries;
    score g

let solve_part2 () =
  let g = read_input () in
  let n = complete_loop g in
  let () = Format.printf "%a\n%!" pp_grid g in
  Solution.result "%d" n