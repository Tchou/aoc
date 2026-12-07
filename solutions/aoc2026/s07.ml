open Utils
open Syntax
include Solution.Default

type loc = 
    At of (float * float)
  | Rel of (float * float) * string
  | Mid of string * string


let parse_loc id by_name s =
  let add s = 
    if by_name %? s then s 
    else 
      let idx = incr id; !id in
      by_name.%{s} <- idx;
      s
  in
  let so x = Scanf.sscanf_opt s x in
  let*% () = so "%[A-Z] is at %.0f,%.0f" 
      (fun s x y -> (add s), At (x, y)) in
  let*% () = so "%[A-Z] is %.0f,%.0f from %[A-Z]" 
      (fun s x y d -> (add s), Rel ((x, y), add d)) in
  let*% () = so "%[A-Z] is between %[A-Z] and %[A-Z]" 
      (fun s a b ->(add s), Mid(add a, add b)) in
  failwith ("Invalid location " ^ s)


let read_input () =
  let tbl = ~%[] in
  let by_name = ~%[] in
  let id = ref ~-1 in 
  Iter.(In.lines () |> 
        map (parse_loc id by_name)
        |> iter (fun (s, loc) ->
            tbl.%{s} <- loc :: (tbl.%?{s} or [])));
  tbl, by_name

let (+~) (x1, y1) (x2, y2) = (x1 +. x2, y1 +.  y2)
let (-~) (x1, y1) (x2, y2) = (x1 -. x2, y1 -.  y2)
let ( *~) k (x, y) = (k *. x, k *. y)
let (/~)  (x, y) k = (x /. k, y /. k)

let rec solve tbl cache id =
  match cache.%?{id} with
    Some _ as r -> r
  | None ->
    let*& p = solve_list tbl cache id (tbl.%?{id} or []) in
    cache.%{id} <- p; Some p
and solve_list tbl cache id =
  function 
    [] -> None
  | loc :: locs ->
    let r = 
      match loc with
        At pos -> Some pos
      | Rel (pos, d) -> 
        let*& pos' = solve tbl cache d in 
        Some (pos +~ pos')
      | Mid (a, b) ->
        let*& p1 = solve tbl cache a in
        let*& p2 = solve tbl cache b in
        Some (p1 +~ ((p2 -~ p1 )/~ 2.0))
    in
    match r with
      None -> solve_list tbl cache id locs
    | Some _ -> r

let solve_part1 () =
  let tbl,_ = read_input () in
  let x, y = solve tbl ~%[] "SHOVEL" |> Option.get in
  Solution.result "%.0f,%.0f" x y 

(**
   Urgh. I hate it. Adapted from AOC2023,day 24 but for rectangular matrices.
   I take no credit except realising that this can somehow be encoded as equations.
*)
module GJ = GaussJordanGen(
  struct
    include Float 
    let is_zero n = abs_float n < 1e-9
    let inv n = 1.0 /. n
  end
  )

let solve_for_var matrix by_name v =
  let ncoef = Hashtbl.length by_name in
  let v_idx = by_name.%{v} in
  let x_idx = ncoef  in
  let y_idx = ncoef + 1 in
  GJ.gauss_jordan ~ncoef matrix |> ignore;
  let row =
    Array.find_opt (fun row ->
        try
          (not (Float.equal 0.0 row.(v_idx))) && (
            for i = 0 to ncoef - 1 do (* exclude the last two columns *)
              let c = row.(i) in
              if i <> v_idx && Float.(not (equal zero c)) then raise Exit
            done;
            true)
        with Exit -> false
      ) matrix 
    |> Option.get
  in row.(x_idx), row.(y_idx)

let make_matrix tbl by_name =
  (* matrices: one column per variable and two last columns are (x, y) *)
  let len = Hashtbl.length by_name + 2 in
  let y_idx = len - 1 in
  let x_idx = len - 2 in
  let mk_row s loc =
    let r = Array.make len 0.0 in
    let () = 
      match loc with
        At (x, y) -> 
        r.(x_idx) <- x; r.(y_idx) <- y;
        r.(by_name.%{s}) <- 1.0
      | Rel ((x, y), d) ->
        r.(x_idx) <- x; r.(y_idx) <- y;
        r.(by_name.%{s}) <- 1.0;
        r.(by_name.%{d}) <- -1.0
      | Mid(a, b) -> 
        r.(by_name.%{s}) <- 2.0;
        r.(by_name.%{a}) <- -1.0 ;
        r.(by_name.%{b}) <- -1.0
    in
    r
  in
  let l = ref [] in
  Iter.(tbl |> items |> iter (fun (s, locs) ->
      locs |> List.iter (fun loc -> l := (mk_row s loc) :: !l)
    ));
  Array.of_list !l

let solve_part2 () =
  let tbl, by_name = read_input () in
  let matrix = make_matrix tbl by_name in
  let x, y = solve_for_var matrix by_name "X" in
  Solution.result "%.0f,%.0f" x y