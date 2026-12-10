open Utils
include Solution.Default
module G = Grid.BytesGrid

let pp_grid fmt g =
  G.iter_lines (fun b ->
      Format.fprintf fmt "%a\n%!" Format.pp_print_bytes b) g

module Region : GRAPH with type t = G.t and type v = Grid.position * char =
struct 
  type t = G.t
  type v = Grid.position * char
  let iter_vertices g f =
    g |> G.iter (fun pos c ->
        if c <> '#' then f (pos, c))

  let iter_succ g (v,c) f =
    assert (c <> '#');
    G.iter4 (fun p c d ->
        if c <> '#' then f ((p,c), 1))
      g v

end

let robots_shelters g =
  let robots : Region.v list ref = ref [] in
  let shelters : Region.v list ref = ref [] in
  Region.iter_vertices g (fun ((pos, c) as v)->
      if c = '@' then robots := v :: !robots
      else if c = 'S' then shelters := v :: !shelters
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

let mdist ((x1,y1),_) ((x2,y2), _) =
  abs (x2 - x1) + abs (y2 - y1)

module Alg=GraphAlgo(Region)

let pp_v fmt ((x, y), c) = Format.fprintf fmt "%c:%d,%d" c x y
let path_to_shelters g robot shelters =
  Format.printf "Starting robot: %a\n%!" pp_v robot;
  let h v = 
    Iter.(shelters
          |> list
          |> map (fun s -> mdist v s)
          |> min_
         ) 
  in
  let module H = Hashtbl.Make(struct type t = Region.v let hash = Hashtbl.hash  let equal = (=) end) in
  let p = Alg.astar (module H) ~h g robot (fun v -> List.mem v shelters) in
  let p = List.tl p |> List.rev in
  (List.hd p, List.length p)

let region_score (g, robots, shelters) =
  let n = List.fold_left (fun (n,_acc) r ->
      let s, d = path_to_shelters g r _acc in
      n+d, List.filter ((<>) s) _acc
    ) (0, shelters) robots
    |> fst
  in Format.printf "Score: %d\n%!" n; n

let map_score l =
  Iter.(l |> list |> map region_score |> prod (int))

let solve_part1 () =
  let l = read_input () in
  let n = map_score l in
  Solution.result "%d" n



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
          List.map (fun (p, c) -> 

              let p' = p +! d in
              let c' = if G.inside g p' then g.G.!(p') else '#' in
              if c' <> '#' then (incr changed; p', c') else p,c 
            ) vl
        in
        if !changed <> 0 then f (vl',!changed)
      ) 
end
module MultiAlg = GraphAlgo(MultiRegion)
let multi_path_to_shelters g robots shelters =
  Format.printf "Starting robot: %a\n%!" (Format.pp_print_list ~pp_sep:(fun fmt () -> Format.fprintf fmt "; ") pp_v) robots;
  let shelters' = List.sort compare shelters in

  let h vl =
    let l = List.map2 mdist vl shelters in
    Iter.(list l |> min_)
  in
  let module H = Hashtbl.Make(struct type t = MultiRegion.v let hash = Hashtbl.hash  let equal = (=) end) in
  let p = MultiAlg.astar (module H) ~h g robots (fun v -> shelters' = List.sort compare v) in
  let p = List.tl p |> List.rev in
  let n = List.length p in
  Format.printf "%d\n%!" n; 
  (List.hd p, n)

let multi_region_score (g, robots, shelters) = 
  multi_path_to_shelters g robots shelters |> snd

let multi_map_score l =
  Iter.(l |> list |> map multi_region_score |> prod (int))

let solve_part2 () =
  let l = read_input () in
  let n = multi_map_score l in
  Solution.result "%d" n
