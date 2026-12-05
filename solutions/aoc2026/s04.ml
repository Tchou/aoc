open Utils
include Solution.Default
(* Here brute force (tried for part 1 and removed) solves part 1 in 30s,
   does not scale to part 2.
   Observation: we are trying to find the smallest prefix that can be repeated
   to match the original string.
   We make the prefix dynamic for the '?'. When we confront an '?' against
   a regular character c, we propagate the constraints:
   - replace '?' in the initial prefix and in all the multiple position, fail if
     we find a c' already there and different from c.
   - continue matching or fail
*)


let animate = add_mode "animate"

let rgb c = match c with
  'r' -> (255,0,0)
  | 'o' -> (255, 0xa5, 0)
  | 'y' -> (255, 0xea, 0)
  | 'g' -> (145, 197, 114)
  | 'b' -> (00, 0x80, 0xfe)
  | 'v' -> (127, 0, 255)
  | _ -> (0x89, 0x89, 0x89)

let render c =
  Ansi.(printf "%a%a%c%a%!" ebg (rgb c) efg (0xff,0xff,0xff) c clear color);
  Unix.sleepf 0.0001

let check_position i n s len =
  let rec loop i c =
    i >= len ||
    let c' = s.[i] in
    if c = c' || c' = '?' then loop (i+n) c
    else if c = '?' then loop (i+n) c'
    else false
  in loop (i+n) s.[i]

(* Can s be a repetition of its prefix of size n ? *)
let try_matching s n =
  let len = String.length s in
  let rec loop i =
    i >= n 
    || (check_position i n s len
        && loop (i+1))
  in loop 0

let printing_cost s =
  let animate = animate () in
  let n = ref 1 in
  while not (try_matching s !n) do incr n done;
  if animate then (String.iter render s; Ansi.printf "\n%!");
  !n

let solve_part1 () =
  Iter.(In.lines ()
        |> map printing_cost
        |> sum int
        |> Solution.result "%d")
let solve_part2 () =
  Iter.(In.lines () |> to_list)
  |> String.concat ""
  |> printing_cost
  |> Solution.result "%d"
