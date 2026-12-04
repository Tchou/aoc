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

   For simplicity we pad the original string to be a multiple of the prefix.
*)
let pad_to_multiple s n =
  let len = String.length s in
  if len < n then invalid_arg "pad_to_multiple";
  let p = (n - len mod n) mod n in
  if p = 0 then s
  (* intialise the remaining chars with the corresponding one in the prefix *)
  else String.init (len + p) (fun i -> if i < len then s.[i] else s.[i mod n])

(* set a byte at all multiple positions or fail if incompatible *)
let rec set_byte  s i n c =
  if i < Bytes.length s then begin
    let u = Bytes.get s i in
    if u = c then () 
    else if u = '?' then Bytes.set s i c
    else raise Exit;
    set_byte s (i+n) n c
  end

(* Can s be a repetition of its prefix of size n ? *)
let try_matching s n =
  let s = pad_to_multiple s n in
  let s = Bytes.of_string s in
  let range = Bytes.length s / n in
  try
    for i = 1 to range - 1 do
      for k = 0 to n - 1 do
        let cs = Bytes.get s (i*n + k) in
        let cp = Bytes.get s k in
        match cs, cp with
          '?', '?' -> () (* can be whatever *)
        | _, '?' -> (* pattern must match cs in the future but can continue *)
          (* Pattern is also a prefix of the string *)
          set_byte s k n cs;
        | '?', _ -> (* String must match cp here and in all future positions *)
          set_byte s k n cp
        | _ -> if cs <> cp then raise Exit
      done
    done;
    true
  with Exit -> false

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
