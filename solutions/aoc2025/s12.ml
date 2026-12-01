open Utils
include Solution.Default

let read_input () =
  Iter.In.lines () |> Iter.fold
    (fun acc s ->
       if String.length s < 3 || (s.[1] <> 'x' && s.[2] <> 'x') then acc else
         Scanf.sscanf s "%dx%d:%[ ]%[0-9 ]" (fun w h _ s -> 
             let approx = 
               s 
               |> String.split_on_char ' '
               |> List.map int_of_string
               |> Iter.list
               |> Iter.(sum int)
             in
             acc + int_of_bool (approx * 9 <= w * h)
           )
    ) 0 
let solve_part1 () =
  let n = read_input () in
  Solution.result "%d" n
let solve_part2 () = ()
