open Utils
include Solution.Default
module G = Grid.BytesGrid

let pp_grid fmt g =
  G.iter_lines (fun b ->
      Format.fprintf fmt "%a\n%!" Format.pp_print_bytes b) g

module V = struct
  type t = Grid.position
  let hash (x, y) = Int.hash x + 17 * Int.hash y
  let equal (x1, y1) (x2, y2) = x1 == x2 && y1 == y2
end
module H = Hashtbl.Make(V)

module Region : GRAPH with type t = G.t and type v = Grid.position =
struct
  type t = G.t
  type v = V.t
  let iter_vertices g f =
    g |> G.iter (fun pos c ->
        if c <> '#' then f pos)

  let iter_succ g v f =
    G.iter4 (fun p c d ->
        if c <> '#' then f (p, 1))
      g v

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

module MultiRegion : GRAPH with type t = Region.t and type v = MultiV.t =
struct
  type t = Region.t
  type v = MultiV.t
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
end
module MultiHash = Hashtbl.Make (MultiV)


let path_to_shelters (type t) (type v) (module H : Hashtbl.S with type key = v)
    (module G : GRAPH with type t = t and type v = v)
    h g robots stop =
  let module Alg = GraphAlgo(G) in
  let p = Alg.astar (module H) ~h g robots stop in
  let p = List.tl p |> List.rev in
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

let region_score1 (g, robots, shelters) =
  let it = Iter.list shelters in
  let h v = Iter.(it |> map (mdist v) |> min_) in
  List.fold_left (fun (n,_acc) r ->
      let s, d = path_to_shelters (module H) (module Region) h g r
          (fun v -> List.exists (V.equal v) _acc)
      in
      n+d, List.filter ((<>) s) _acc
    ) (0, shelters) robots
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
    brobots (MultiV.equal bshelters) |> snd

let solve region_score l =
  Iter.(l |> list |> map region_score |> prod (int))

let solve_part1 () =
  let l = read_input () in
  let n = solve region_score1 l in
  Solution.result "%d" n

let solve_part2 () =
  let l = read_input () in
  let n = solve region_score2 l in
  Solution.result "%d" n
