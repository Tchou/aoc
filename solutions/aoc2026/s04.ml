open Utils
include Solution.Default
(* Here brute force (tried for part 1 and removed) solves part 1 in 30s, 
   does not scale to part 2.
   Observation: we are trying to find the smallest prefix that can be repeated
   to match the original string.
   We make the prefix dynamic for the '?'. When we confront an '?' against
   a regular character, we propagate the constraints:
   - replace '?' in the initial prefix and in all the multiple position.
   - continue matching or fail

*)
(* seriously no break no return… *)
exception Fail
exception Stop

(* set a byte at all multiple positions or fail if incompatible *)
let rec set_byte  s i n c =
  if i < Bytes.length s then begin
    let u = Bytes.get s i in
    if u = c then () 
    else if u = '?' then Bytes.set s i c
    else raise_notrace Fail;
    set_byte s (i+n) n c
  end

(* Can s be a repetition of its prefix of size n ? *)
let try_matching s n =
  let slen = String.length s in
  let s = Bytes.of_string s in
  let range = slen / n + (if slen mod n = 0 then 0 else 1) in
  try
    for i = 1 to range - 1 do
      for k = 0 to n - 1 do
        if i * n + k >= slen then raise_notrace Stop; (* raised on the last round if incomplete *)
        let cs = Bytes.get s (i*n + k) in
        let cp = Bytes.get s k in
        match cs, cp with
          '?', '?' -> () (* can be whatever *)
        | (c, '?') | ('?', c) -> (* pattern must match cs in the future but can continue *)
          (* Pattern is also a prefix of the string *)
          set_byte s k n c;
        | _ -> if cs <> cp then raise_notrace Fail
      done
    done;
    true
  with Fail -> false
     | Stop -> true

let printing_cost s =
  let slen = String.length s in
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
