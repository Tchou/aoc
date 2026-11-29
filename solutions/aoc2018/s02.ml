open Utils
open Syntax
include Solution.Default

let has2_3 s =
  let map = ~%[] in
  String.iter (fun c -> map.%{c} <- 1 + (map.%?{c} or 0)) s;
  let c2, c3 = Hashtbl.fold (fun _ n (acc2, acc3) ->
      (acc2 + int_of_bool (n=2)), (acc3 + int_of_bool (n = 3))) map (0,0)
  in
  (c2 > 0, c3 > 0)

let read_input () = Iter.In.lines ()

let count l =
  let i2, i3 = Iter.fold (fun (acc2, acc3) s ->
      let i2, i3 = has2_3 s in
      acc2 + int_of_bool i2, acc3 + int_of_bool i3
    ) (0, 0) l
  in i2 * i3

let solve_part1 () =
  let letters  = read_input () in
  let n = count letters in
  Solution.result "%d" n

let differ_by_one (s1, s2) =
  assert (String.length s1 = String.length s2);
  let count = ref 0 in
  let acc = ref [] in
  String.iteri (fun i c ->
      if c = s2.[i] then acc := c ::!acc
      else incr count) s1;
  if !count = 1 then Some (
      List.rev !acc |> String.implode)
  else None

let find_ids ids =
  Iter.(ids
        |> pairs ~sym:false ~refl:false
        |> find_map differ_by_one
        |> Option.get)

let solve_part2 () =
  let ids = read_input () in
  let s = find_ids ids in
  Solution.result "%s" s
