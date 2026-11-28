open Utils
include Solution.Default
let extract q =
  if Queue.is_empty q then invalid_arg "extract";
  while Queue.length q > 1 do Queue.drop q done;
  Queue.pop q
let solve input =
  let code = Intcode.read () in
  let state = Intcode.make_state code in
  let () = Queue.push input state.stdin in
  let _ = Intcode.eval state in
  let n = extract state.stdout in
  Solution.result "%d" n

let solve_part1 () = solve 1
let solve_part2 () = solve 5

