open Utils
include Solution.Default

let read_input () =
  let intervals =
    Iter.(In.scan ~stop:String.is_empty "%d-%d"
            (fun a b -> Interval.make_inc a b)|> to_list)
  in
  let ids = Iter.(In.scan "%d" Fun.id |> to_list) in
  intervals|>Interval.Set.of_list, ids

let count_ids intervals ids =
  Iter.(ids |> list |> count_if (fun i -> Interval.Set.mem i intervals))

let count_intervals (int_list : Interval.Set.t) _ =
  Iter.((int_list :> Interval.t list)
        |> list
        |> map Interval.length
        |> sum int)
let solve count () =
  let ints, ids = read_input () in
  let n = count ints ids in
  Solution.result "%d" n
let solve_part1 = solve count_ids
let solve_part2 = solve count_intervals
