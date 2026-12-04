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

(* seriously no break no return… *)
exception Fail
exception Stop

(* set a byte at all multiple positions or fail if incompatible *)
let rec propagate s i n c =
  if i < Bytes.length s then begin
    let u = Bytes.get s i in
    if u = '?' then Bytes.set s i c
    else if u <> c then raise_notrace Fail;
    propagate s (i+n) n c
  end

(* Can s be a repetition of its prefix of size n ? *)
let try_matching s n =
  let slen = String.length s in
  let s = Bytes.of_string s in
  let range = slen / n + (int_of_bool (slen mod n <> 0)) in
  try
    for i = 1 to range - 1 do
      for k = 0 to n - 1 do
        let idx = i * n + k in
        if idx >= slen then raise_notrace Stop; (* raised on the last round if incomplete *)
        let cs = Bytes.get s idx in
        let cp = Bytes.get s k in
        if cs <> cp then (* pattern and string disagree *)
          (* if one of the char is '?' (and the other isn't), propagate *)
          if cs = '?' then propagate s k n cp
          else if cp = '?' then propagate s k n cs
          else raise_notrace Fail
      done
    done;
    true
  with Fail -> false
     | Stop -> true

let printing_cost s =
  let rec loop n =
    if try_matching s n then n
    else loop (n+1) (* verify prefix slen - 1 always works *)
  in
  loop 1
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
