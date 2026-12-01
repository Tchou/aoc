open Utils
open Syntax

include Solution.Default

let load_input () =
  let tree = ~%[] in
  Iter.(In.lscan "%s %s bags contain%[ a-z0-9,]." 
        |> iter (fun A.[key1; key2; s] ->
            let key = key1 ^ " " ^ key2 in
            let l =
              match String.split_on_char ',' s with
                [" no other bags" ] -> []
              | l -> List.map (fun s -> match String.split_on_char ' ' s with
                    [ ""; n; a; b; ("bag"|"bags")] -> (int_of_string n, a ^ " " ^ b)
                  | _ -> assert false
                ) l
            in tree.%{key} <- l
          ));
  tree

let rec has_shiny_gold cache tree k =
  match cache.%?{k} with
    Some b -> b
  | None ->
    let content = tree.%{k} in
    let res =
      List.exists
        (fun (_, k') -> k' = "shiny gold" || has_shiny_gold cache tree k')
        content
    in
    cache.%{k} <- res;
    res

let count_shiny_gold tree =
  let cache = ~%[] in
  let open Iter in
  tree
  |> keys
  |> count_if (has_shiny_gold cache tree)

let solve_part1 () =
  load_input ()
  |> count_shiny_gold
  |> Solution.result "%d"


let rec count_bags k tree =
  1 + Iter.(tree.%{k}
            |> list
            |> map (fun (n, k') -> n * count_bags k' tree)
            |> sum int)
let solve_part2 () =
  load_input ()
  |> count_bags "shiny gold"
  |> pred
  |> Solution.result "%d"

