open Utils
open Syntax
include Solution.Default
module G = Grid.StringGrid

(*
##.## ##.## ##.## ##.## ##.##
###.# #..## ##..# ##..# ###.#
..#.. ..#.. ..#.. ..#.. ..#..           9 2 t t 9
#.### ##..# #..## #..## #.###           2 9 2 9 t
##.## ##.## ##.## ##.## ##.##           T T t 2 T
##.## ##.## ##.## ##.## ##.##           t t t 2 9
#..## ###.# #..## ###.# ##..#           9 9 t 9 t
..#.. ..#.. ..#.. ..#.. ..#..
##..# #.### ##..# #.### #..##
##.## ##.## ##.## ##.## ##.##

##.## ##.## ##.## ##.## ##.##
##..# ##..# ##..# #..## ##..#
SO#OO OO#OO OO#.. ..#OO OO#OO
#OOO# #OOO# #OO## ##OO# #OOO#
##.## ##.## ##O## ##O## ##.##

##.## ##.## ##O## ##O## ##.##
##..# ##..# ##OO# #OO## ###.#
..#.. ..#.. ..#OO OO#.. ..#..
#..## #..## #..## ##..# #.###
##.## ##.## ##.## ##.## ##.##

##.## ##.## ##.## ##.## ##.##
###.# ###.# ##..# ###.# ##..#
..#.. ..#.. ..#.. ..#.. ..#..
#.### #.### #..## #.### #..##
##.## ##.## ##.## ##.## ##.##

Room always ever have one exit exactly in the middle of each border.
All rooms have the same sizes.
By exploration we remark that to traverse a room from one edge to the other,
the shortest is always from the middle of the edge to the middle of the
other edge. In other words, at any depth, we only need to consider the midpoint
of edges. So, we have the recurrence relation that
   T
  LXR   depth:n edge:Left
   B

We are on cell X at depth:n. Assume we entered in X from edge Left.
the neighbour in all directions of X is:
T : distance to traverse the grid X, depth (n - 1) from its left edge to its top edge,
Call d this distance.
we reach neighbour { (x, y-1); depth; edge = Bottom } with distance d.

We start from { (0, h/2); depth = 8; edge = Left }
We want to reach { (w-1, h/2), depth = 8, edge = Right }
And then, for a given input, the distance to traverse a tile is a function from:
- the tile symbol
- the depth
- the start edge
- the end edge
We can memoize. To speed things up a bit, we pack the graph vertices in one int.

*)

(* Need to carefully define *)
type room = { name : char; recursive : G.t; mundane: G.t }
type rooms = (char, room) Hashtbl.t
type edge = Top | Bottom | Left | Right | Middle
let edge_to_int = function 
    Top -> 0
  | Bottom -> 1
  | Left -> 2
  | Right -> 3 
  | Middle -> 4

let int_to_edge = function 
    0 -> Top
  | 1 -> Bottom
  | 2 -> Left
  | 3 -> Right
  | 4 -> Middle
  | _ -> assert false 

module Coord =
struct
  type t = int
  let equal = Int.equal
  let hash = Int.hash
  let pack (x, y) c depth edge room_id =
    x +
    (y lsl 8) +
    (Char.code c lsl 16) + 
    (depth lsl 24) + 
    (edge_to_int edge lsl 32) + 
    (Char.code room_id lsl 40)

  let pos i = i land 0xff, (i lsr 8) land 0xff
  let c i = (Char.unsafe_chr ((i lsr 16)land 0xff))
  let depth i = (i lsr 24) land 0xff
  let edge i = int_to_edge ((i lsr 32) land 0xff)
  let room_id i = (Char.unsafe_chr ((i lsr 40)land 0xff))

end

type coord = { pos : Grid.position; c : char; depth : int; edge : edge; room_id : string; }

let pp_edge fmt edge =
  Format.fprintf fmt "%s" 
    (match edge with Top -> "Top" | Bottom -> "Bottom" | Left -> "Left" | Right -> "Right" | Middle -> "Middle")

let read_room () =
  let open Iter in
  let open Scanf in
  let name =  sscanf (In.line ()) "Room \"%[^\"]\"" (fun c -> c.[0]) in
  let _  = In.line () in
  let recursive = G.read_until String.is_empty in
  let mundane = G.read_until String.is_empty in
  {name; recursive;mundane}

(* Debug code used to check the invariants *)
let check_grid g =
  let dots = ref 0 in
  let w = G.width g in 
  let h = G.height g in
  G.iter (fun (x,y) c ->
      if (x = 0 || x =  w-1) && c = '.' then (
        assert (y = h/2); incr dots);
      if (y = 0 || y =  h-1) && c = '.' then (
        assert (x = w/2); incr dots)) g;
  assert (!dots = 4)

let check_dims rooms =
  let w = ref ~-1 in
  let h = ref ~-1 in
  Hashtbl.iter (fun _ r ->
      check_grid r.mundane;
      if !w < 0 then w := (G.width r.recursive);
      if !h < 0 then h := (G.height r.recursive);
      if G.width r.recursive <> !w ||
         G.height r.recursive <> !h ||
         G.width r.mundane <> !w ||
         G.height r.mundane <> !h then assert false) rooms;
  rooms

let read_input () =
  let rooms = ~%[] in
  try
    while true do
      let room = read_room () in
      rooms.%{room.name} <- room;
      Iter.In.line () |> ignore
    done
  with End_of_file -> 
    check_dims rooms

let pp_grid fmt g =
  G.iter_lines (Format.fprintf fmt "%s\n") g 

(* debugging function , allows us to see that a grid can only be traversed
   from the middle of an edge.
   Running it on unfolded grids of depth 1 and 2 we see that the entrance
   and exit are always in the middle of the edge.
*)
let shortest_on_grid n g =
  let bfs start stop =
    let q = Queue.create () in
    let () = Queue.add (start, 0) q in
    let visited = ~%[] in
    let rec loop () =
      if Queue.is_empty q then None
      else
        let pos, d = Queue.pop q in
        if pos = stop then Some d else
          let () = visited.%{pos} <- () in
          let () =
            G.iter4 (fun pos' c _ ->
                if c <> '#' && not (visited %? pos') then
                  Queue.add (pos', d+1) q
              ) g pos in
          loop ()
    in
    loop ()
  in
  let left = ref [] in
  let right = ref [] in
  let top = ref [] in
  let bottom = ref [] in
  let w = G.width g in
  let h = G.height g in
  let () = G.iter (fun ((x, y) as p) c -> 
      if c = '.' then 
        if x = 0 then left := p :: !left
        else if x = w -1 then right := p :: !right
        else if y = 0 then top := p :: !top
        else if y = h -1 then bottom := p :: !bottom
    ) g
  in
  Format.printf "Grid: %s : (%d x %d)\n%!" n w h;
  let () = if false then Format.printf "%a\n%!" pp_grid g in
  let all_dirs = [(Left, !left); (Right, !right); (Top, !top); (Bottom, !bottom)] in 
  Iter.(list all_dirs |> pairs ~sym:false ~self:false 
        |> iter (fun ((di, li), (df, lf)) ->
            Format.printf "  %a <-> %a\n%!" pp_edge di pp_edge df;
            product (list li) (list lf)
            |> iter (fun ((xi,yi) as start, ((xf,yf) as stop)) ->
                bfs start stop |> Option.iter (fun d ->
                    Format.printf "    %d,%d <-> %d, %d : len=%d\n%!"
                      xi yi xf yf d
                  )
              )

          ));
  Format.printf "\n--\n%!" 

(* Translate from the grid library to edges *)
let dir_to_edge d = List.assoc d Grid.[north, Top; east, Right; south, Bottom; west, Left;(0,0),Middle ]
let edge_of_pos g (x, y) =
  let w = G.width g in
  let h = G.height g in
  if x = 0 && y = h/2 then Left
  else if x = w-1 && y = h/2 then Right
  else if x = w/2 && y = 0 then Top
  else if x = w/2 && y = h-1 then Bottom
  else Middle
let pos_of_edge g e =
  let w = G.width g in
  let h = G.height g in
  match e with
    Top -> (w/2, 0)
  | Bottom -> (w/2, h-1)
  | Left -> (0, h/2)
  | Right -> (w-1, h/2)
  | Middle -> assert false

let cross = function 
    Top -> Bottom 
  | Bottom -> Top
  | Left -> Right
  | Right -> Left
  | Middle -> assert false



module rec Room : sig 
  include GRAPH with type t = rooms and type v = Coord.t
  val iter_vertices_full : t -> int -> char -> (v -> unit) -> unit
  val shortest_distance : t -> char -> int -> edge -> edge -> int option
end =
struct 
  type t = rooms
  type v = Coord.t

  let iter_vertices rooms _f = assert false (* too many ! *)

  module A = GraphAlgo(Room) (* WOOT, recursive modules ! *)

  (* debug: can be used to unfold the grid *)
  let pow x y = int_of_float ((float x) ** (float y))
  let rec iter_vertices_rec ~depth ~first_col ~first_row ~name ~rooms f =
    (* Explicitly unfold vertices, not practical for depth > 2 *)
    let room = rooms.%{name} in
    let room_id = name in
    if depth = 0 then 
      let grid = room.mundane in
      G.iter (fun (x, y) c ->
          let x = x+first_col in
          let y = y+first_row in
          f (Coord.pack (x, y) c depth Top room_id);
          f (Coord.pack (x, y) c depth Left room_id);
          f (Coord.pack (x, y) c depth Bottom room_id);
          f (Coord.pack (x, y) c depth Right room_id)
        ) room.mundane
    else
      G.iter (fun (x, y) c ->
          (* the width of each cell is the width of the corresponding grid x that grid width *)
          iter_vertices_rec ~depth:(depth - 1)
            ~first_col:(first_col + (x*pow (G.width room.recursive) (depth)))
            ~first_row:(first_row + (y*pow (G.height room.recursive) (depth)))
            ~name:c ~rooms f
        ) room.recursive

  (* debug  *)
  let iter_vertices_full rooms depth name f = iter_vertices_rec
      ~depth ~first_col:0 ~first_row:0
      ~name ~rooms f

  module Memo = Hashtbl.Make (Coord)

  let shortest_distance g cur_c depth efrom eto =
    let room_id = cur_c in
    let room = g.%{room_id} in
    let grid = if depth = 0 then room.mundane else room.recursive in

    let (xs,ys) as stop_pos = pos_of_edge grid eto in

    let h i = 
      let x, y = Coord.pos i in
      pow (G.width grid) depth * abs (xs - x) + abs (ys - y) in
    let start_pos = pos_of_edge grid efrom in
    let c = grid.G.!(start_pos) in 
    let start = Coord.pack start_pos c depth efrom room_id in
    let stop w = 
      let pos = Coord.pos w in
      let edge = Coord.edge w in
      pos = stop_pos && edge = eto
    in
    (* to traverse cell c at depth d from efrom to eto *)
    try 
      let d, p = A.astar_full (module Memo) ~h g start stop in
      Some (d)
    with Not_found -> None

  let pack c d e t =
    (Char.code c) lor
    (d lsl 8) lor
    (edge_to_int e lsl 16) lor
    (edge_to_int t lsl 24)

  let shortest_distance  =
    let memo = Memo.create 64 in
    fun g c d e t ->
      let key = pack c d e t in
      match Memo.find_opt memo key with
        Some d -> d
      | None -> 
        let o = shortest_distance g c d e t in
        Memo.add memo key o; o

  let iter_succ g v f =
    let pos = Coord.pos v in
    let c = Coord.c v in
    let depth = Coord.depth v in
    let edge = Coord.edge v in
    let room_id = Coord.room_id v in
    if depth = 0 then (* at ground level, just iterate the grid *)
      let grid = g.%{room_id}.mundane in
      G.iter4 (fun pos' c' _ ->
          if c' = '.' then
            f (Coord.pack pos'  c' depth (edge_of_pos grid pos') room_id , 1)
        ) grid pos
    else 
      let grid = g.%{room_id}.recursive in
      (* We can't use G.iter4 *)
      Grid.dir4 |> List.iter (fun dir -> (* Always explore the 4 directions. *)
          let dest_edge = dir_to_edge dir in
          if edge = dest_edge then begin (* we can try to cross the edge *) 
            let pos' = Grid.(pos +! dir) in
            if G.inside grid pos' then
              f (Coord.pack pos' grid.G.!(pos') depth (cross edge) room_id, 1)
          end else
            match shortest_distance g c (depth-1) edge dest_edge with
              None -> ()
            | Some d -> f (Coord.pack pos c depth dest_edge room_id, d)
        )

end

(* Unfold explicitely *)
let explicit_grid ?(name='T') depth rooms =
  let w = ref 0 in
  let h = ref 0 in 
  let t = ~%[] in
  Room.iter_vertices_full rooms depth name (fun v ->
      let x, y = Coord.pos v in
      let c = Coord.c v in 
      t.%{x, y} <- c;
      w := max !w x;
      h := max !h y;
    );
  let g = G.init (!h+1) (fun y ->
      String.init (!w+1) (fun x ->
          t.%{x,y})
    )
  in g


let min_distance rooms depth =
  Room.shortest_distance rooms 'T' depth Left Right |> Option.get

let solve_part1 () =
  let rooms = read_input () in
  (* Damn instructions, 8 unfolding = depth 9 ! *)
  let d = min_distance rooms 9 in

  Solution.result "%d" d



