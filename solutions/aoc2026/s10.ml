open Utils
include Solution.Default
module G = Grid.BytesGrid

module type AGRAPH = sig
  include GRAPH
  type color
  val animate : t -> v list -> color -> float -> unit
end

let pp_grid fmt g =
  G.iter_lines (fun b ->
      Format.fprintf fmt "%a\n%!" Format.pp_print_bytes b) g

let wall = 80,80,80
let shelter = 10,200,10
let render_grid g =
  let open Ansi in
  printf "%a%a%a%!" clear screen move_cursor (1,1) hide_cursor ();
  G.iter_lines (fun row ->
      Bytes.iter (fun c ->
          let s, col =
            if c = '#' then "█",wall
            else if c = 'S' then
              "🮶", shelter
            else " ", (0,0,0)
          in
          printf "%a%s%a" efg col s clear color
        ) row;
      printf "\n%!"
    ) g

let render_cell prev cur rgb =
  let open Ansi in
  let i,j = prev in
  printf "%a%a%a %a%!" move_cursor (j+1, i+1)
    efg (0,0,0) ebg rgb
    clear color;
  let i, j = cur in
  printf "%a%a%a🯅%a%!" move_cursor (j+1, i+1)
    efg (0,0,0) ebg rgb
    clear color
let delay = 0.75

module V = struct
  type t = Grid.position
  let hash (x, y) = Int.hash x + 17 * Int.hash y
  let equal (x1, y1) (x2, y2) = x1 == x2 && y1 == y2
end
module H = Hashtbl.Make(V)

module Region : AGRAPH with type t = G.t and type v = Grid.position and type color = Ansi.rgb =
struct
  type t = G.t
  type v = V.t
  type color = Ansi.rgb
  let iter_vertices g f =
    g |> G.iter (fun pos c ->
        if c <> '#' then f pos)

  let iter_succ g v f =
    G.iter4 (fun p c d ->
        if c <> '#' then f (p, 1))
      g v

  let animate g p col delay =
    render_grid g;
    let rec loop p =
      match p with
        [] | [ _ ] -> ()
      | prev::((cur::_) as pp) ->
        render_cell prev cur col;
        Unix.sleepf (delay *. 1. /. (sqrt (float (G.width g * G.height g))));
        loop pp
    in
    loop ((List.hd p)::p)

end

module MultiV =  struct
  type t = Bytes.t
  let hash l = String.hash (Bytes.unsafe_to_string l)
  let equal l1 l2 = Bytes.equal l1 l2
  let[@inline always] pack x y = x lsl 8 lor y
  let[@inline always] unpack d = (d lsr 8), (d land 0xff)

  let[@inline always] move g w h dir dst len =
    let changed = ref false in
    for k = 0 to len - 1 do
      let x,y = unpack (Bytes.get_uint16_be dst (2*k)) in
      let i, j = dir in
      let x' = x+i in
      let y' = y+j in
      if x' >= 0 && y' >= 0 && x' < w && y' < h
         && Bytes.unsafe_get (G.get_line g y') x' <> '#'
      then (if not !changed then changed := true;
            Bytes.set_uint16_be dst (2*k) (pack x' y'));
    done;
    !changed



end

module MultiRegion : AGRAPH with type t = Region.t and type v = MultiV.t and type color = Ansi.rgb list =
struct
  type t = Region.t
  type v = MultiV.t
  type color = Ansi.rgb list
  let dirs4 = [|(0,1);(1,0);(-1,0);(0,-1)|]
  let iter_vertices _ f = assert false
  let iter_succ g vl f =
    let w = G.width g in
    let h = G.height g in
    let len = Bytes.length vl / 2 in
    for d = 0 to 3 do
      let dst = Bytes.copy vl in
      if MultiV.move g w h dirs4.(d) dst len then f (dst, 1);
    done

  let to_list v =
    let res = ref [] in
    let len = Bytes.length v / 2 in
    for i = 0 to len - 1 do
      let p = MultiV.unpack (Bytes.get_uint16_be v (2*i)) in
      res := p :: !res;
    done;
    List.rev !res

  let animate g p col delay =
    render_grid g;
    let rec loop p =
      match p with
        [] | [ _ ] -> ()
      | prev::((cur::_) as pp) ->
        let p = to_list prev in
        let c = to_list cur in
        let l = List.map2 (fun p c -> p, c) p c in
        List.iter2 (fun (p, c) col -> render_cell p c col) l col;
        Unix.sleepf (delay *. 1. /. (sqrt (float (G.width g * G.height g))));
        loop pp
    in
    loop ((List.hd p)::p)
end
module MultiHash = Hashtbl.Make (MultiV)

let animate = add_mode "animate"

let path_to_shelters (type t) (type v) (type c) (module H : Hashtbl.S with type key = v)
    (module G : AGRAPH with type t = t and type v = v and type color = c)
    h g robots stop color delay =
  let module Alg = GraphAlgo(G) in
  let p_orig = Alg.astar (module H) ~h g robots stop in
  let p = List.tl p_orig |> List.rev in
  if animate () then (G.animate g p_orig color delay; Ansi.printf "\n\n%!");
  (List.hd p, List.length p)


let robots_shelters g =
  let robots : Region.v list ref = ref [] in
  let shelters : Region.v list ref = ref [] in
  Region.iter_vertices g (fun pos ->
      let c = g.G.!(pos) in
      if c = '@' then robots := pos :: !robots
      else if c = 'S' then shelters := pos :: !shelters
    );
  !robots, !shelters

let read_input () =
  let l = ref [] in
  try
    while true do
      let g = G.read_until String.is_empty in
      let r, s = robots_shelters g in
      l := (g,r, s) :: !l
    done;
    failwith "Parsing error"
  with End_of_file -> List.rev !l

let mdist (x1,y1) (x2,y2) = abs (x2 - x1) + abs (y2 - y1)

(* Split the color wheel in n colors, with about [a] lightness *)
let palette ?(a = 0.65) n =
  let b = 1. -. a in
  List.init n (fun i ->
      let t = 2. *. Float.pi *. float i /. float n in
      let ch k =
        let phase = 2. *. Float.pi *. float k /. 3. in
        int_of_float (255. *. (a +. b *. cos (t -. phase)))
      in
      (ch 0, ch 1, ch 2))

let region_score1 (g, robots, shelters) =
  let it = Iter.list shelters in
  let colors = palette (List.length robots) in
  let col r = List.find_index ((=) r) robots |> Option.get |> List.nth colors  in
  let h v = Iter.(it |> map (mdist v) |> min_) in
  List.fold_left (fun (n,_acc) r ->
      let s, d = path_to_shelters (module H) (module Region) h g r
          (fun v -> List.exists (V.equal v) _acc) (col r) 1.0
      in
      n+d, List.filter ((<>) s) _acc
    ) (0, shelters) (List.rev robots)
  |> fst

let to_bytes vl =
  let b =Buffer.create 16 in
  List.iter (fun (x, y) -> Buffer.add_uint16_be b (MultiV.pack x y)) vl;
  Buffer.to_bytes b

(* A good heristic is the distance from a cell to the destination *)
let dist_to_shelters g shelters =
  let cache = Array.make 0x10000 (-1) in
  let q = Queue.create () in
  let rec loop () =
    if not (Queue.is_empty q) then begin
      let d,pos = Queue.pop q in
      G.iter4  (fun ((x, y) as p) c _ ->
          if c <> '#' then
            let idx = MultiV.pack x y in
            if cache.(idx) < 0 then begin
              cache.(idx) <- d + 1;
              Queue.add (d+1, p) q;
            end) g pos;
      loop ()
    end
  in
  shelters |> List.iter (fun p ->
      Queue.clear q;
      Queue.add (0, p) q;
      loop ());
  cache


let region_score2 (g, robots, shelters) =
  let bshelters = to_bytes shelters in
  let brobots = to_bytes robots in
  let dist = dist_to_shelters g shelters in
  let colors = palette (List.length robots) in
  let len = Bytes.length brobots / 2 in
  let h v =
    let mx = ref min_int in
    for i = 0 to len - 1 do
      let xy = Bytes.get_uint16_be v (2*i) in
      let d = dist.(xy) in
      if d > !mx then mx := d;
    done;
    !mx
  in
  path_to_shelters (module MultiHash) (module MultiRegion) h g
    brobots (MultiV.equal bshelters) colors 1.0 |> snd

let solve region_score l =
  Iter.(l |> list |> map region_score |> prod (int))

let solve_part1 () =
  let l = read_input () in
  let n = solve region_score1 l in
  Solution.result "%d" n

let solve_part2 () =
  let l = read_input () in
  let n = solve region_score2 l in
  Gc.full_major ();
  Format.printf "%f\n%!" (Gc.allocated_bytes ());
  Solution.result "%d" n
