open Utils
include Solution.Default


let display = Array.make_matrix 6 50 false

type instr = Rect | Row | Col

let split2 s =
  match String.split_on_char ' ' s with
    x :: y :: r -> (x, y, String.concat " " r)
  | _ -> invalid_arg "split2"

let read_input () =
  let open Scanf in
  let open String in
  Iter.(In.lines () 
        |> map (fun s ->
            match split_first ~sep:" " s with
            | Some ("rect", d) ->sscanf d "%dx%d" (fun i j -> Rect, (i,j))
            | Some ("rotate", r) -> begin
                match split_first ~sep:" " r with
                  Some ("row", r) -> sscanf r "y=%d by %d" (fun i j -> Row ,(i, j))
                | Some ("column", r) -> sscanf r "x=%d by %d" (fun i j -> Col ,(i, j))
                | _ -> assert false
              end
            | _ -> assert false
          ))
let mk_rect w h =
  for j = 0 to h - 1 do
    for i = 0 to w - 1 do
      display.(j).(i) <- true
    done
  done
let rotate_col =
  let tmp  = Array.make 6 false in
  fun c n ->
    for i = 0 to 5 do
      tmp.(i) <- display.(i).(c);
    done;
    for i = 0 to 5 do
      display.((i+n) mod 6).(c) <- tmp.(i);
    done
let rotate_row =
  let tmp  = Array.make 50 false in
  fun r n ->
    for i = 0 to 49 do
      tmp.(i) <- display.(r).(i);
    done;
    for i = 0 to 49 do
      display.(r).((i+n) mod 50) <- tmp.(i);
    done

let show () =
  let buf = Buffer.create 16 in
  let fmt = Format.formatter_of_buffer buf in
  for i = 0 to 5 do
    for j = 0 to 49 do
      Format.fprintf fmt "%s" (if display.(i).(j) then "\u{2588}" else " ")
    done;
    Ansi.fprintf fmt "\n"
  done;
  Format.pp_print_flush fmt ();
  Buffer.contents buf

let eval l =
  Iter.iter (fun (i, (x, y)) ->
      match i with
        Rect -> mk_rect x y
      | Col -> rotate_col x y
      | Row -> rotate_row x y

    ) l

let count_on () =
  let c = ref 0 in
  Array.iter (Array.iter (fun b -> if b then incr c)) display;
  !c
let solve_part1 () =
  let l = read_input () in
  eval l;
  let c = count_on () in
  Solution.result "%d" c


let solve_part2 () =
  let l = read_input () in
  eval l;
  let s = show () in
  Solution.result "%s" s

