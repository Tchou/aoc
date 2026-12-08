open Utils
include Solution.Default

type cfg = { seed : string; length : int; start : int }
let read_input () =
  let open Iter in
  let ss s = Scanf.sscanf s in
  let seed = ss (In.line ()) "Seed: %s" Fun.id in
  let start = ss (In.line ()) "Password start: %d" Fun.id in
  let length = ss (In.line ()) "Password length: %d" Fun.id in
  { seed; start; length }

let generate cfg =
  let buff = Buffer.create 16 in
  Buffer.add_string buff cfg.seed;
  let i = ref 0 in
  while Buffer.length buff < cfg.start + cfg.length do
    for k = 2 * !i downto !i do
      Buffer.add_char buff (Buffer.nth buff k);
    done;
    incr i;
  done;
  Buffer.sub buff (cfg.start - 1) cfg.length

let solve_part1 () =
  let cfg = read_input () in
  let s = generate cfg in
  Solution.result "%s" s

(* naive solution does not scale. We see that the we add the following ranges:
   tri(i)+|seed|, 2*i, i
   where tri(i) is the ith triangular number.

*)
let tri n = if n land 1 = 0
  then (* avoid overflow *) 
    n/2 * (n+1)
  else
    n * (n+1)/2

(* largest n with tri n <= k, for k >= 0 *)
let tri_root k =
  let n = int_of_float ((sqrt (8. *. float k +. 1.) -. 1.) /. 2.) in
  if tri n > k then n - 1
  else if tri (n + 1) <= k then n + 1
  else n

let rec nth cfg k =
  let len = String.length cfg.seed in
  if k < len then
    cfg.seed.[k]
  else
    let n = tri_root (k - len) in
    let i = tri (n) + len in
    let k' = 2*n - (k - i) in
    nth cfg k'

let find_pass cfg =
  let start = cfg.start - 1 in
  let b = Buffer.create cfg.length in
  for k = start to start + cfg.length - 1 do
    let c = nth cfg k in
    Buffer.add_char b (nth cfg k);
  done;
  Buffer.contents b

let solve_part2 () =
  let cfg = read_input () in
  let cfg = { cfg with start = cfg.start + 100000000000000 } in
  let s = find_pass cfg in
  Solution.result "%s" s