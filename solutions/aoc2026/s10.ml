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
  type t = V.t list
  let hash l = List.fold_left (fun acc (x, y) -> Int.hash x + 17 * Int.hash y + 41 * acc) 0 l
  let equal l1 l2 = List.equal (fun (x1,y1) (x2, y2) -> x1 == x2 && y1 == y2) l1 l2
end
module MultiHash = Hashtbl.Make (MultiV)
module MultiRegion : GRAPH with type t = Region.t and type v = Region.v list =
struct 
  type t = Region.t
  type v = Region.v list


  let iter_vertices _ f = assert false
  let iter_succ g vl f =
    let open Grid in
    dir4 |> List.iter (fun d -> 
        let changed = ref 0 in
        let vl' = 
          List.map (fun p -> 
              let p' = p +! d in
              if G.inside g p' && g.G.!!(p') <> '#'  then (incr changed; p') else p
            ) vl
        in
        if !changed <> 0 then f (vl',1)
      ) 
end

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

let region_score2 (g, robots, shelters) = 
  let h v = Iter.(List.map2 mdist v shelters |> list |> max_) in
  let _s, d = path_to_shelters (module MultiHash) (module MultiRegion) h g 
      robots (MultiV.equal shelters)
  in
  Format.printf "%dx%d: %d\n%!" (G.width g)(G.height g) d; 
  d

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
