open Utils
open Syntax
include Solution.Default

type op = Add of int | Sub of int
type test = Lt of int | Gt of int
type instr = op * test option

let pp_i fmt (i,op) =
  let open Format in
  let () = match i with
      Add x -> fprintf fmt "acc = acc + %d" x
    | Sub x -> fprintf fmt "acc = %d - acc" x
  in
  match op with
    None -> () 
  | Some Lt d -> fprintf fmt " if acc < %d" d
  | Some Gt d -> fprintf fmt " if acc > %d" d

let parse_instr s =
  let so x = Scanf.sscanf_opt s x in
  let*% () = so "acc = acc + %d if acc %[<>] %d" 
      (fun d1 s d2 -> 
         Add d1, Some (if s = "<" then Lt d2 else Gt d2)) in
  let*% () = so "acc = %d - acc if acc %[<>] %d" 
      (fun d1 s d2 -> Sub d1, Some (if s = "<" then Lt d2 else Gt d2)) in
  let*% () = so "acc = acc + %d" (fun d -> Add d, None) in
  let*% () = so "acc = %d - acc" (fun d -> Sub d, None) in
  failwith ("Invalid instruction " ^ s)

let read_input () = Iter.(In.lines () |> map parse_instr |> to_list)
let eval_op acc = function Add d -> acc + d | Sub d -> d - acc 
let eval_instr acc (i, cond) =
  match cond with
    None -> eval_op acc i
  | Some Lt d -> if acc < d then eval_op acc i else acc
  | Some Gt d -> if acc > d then eval_op acc i else acc

let eval init instrs = List.fold_left eval_instr init instrs

let rev_eval_op acc = function Add d -> acc - d | Sub d -> d - acc 

let pinf = 1 lsl 60
let minf = - pinf
let (|||) = Interval.Set.cup
let (&&&) (s1:Interval.Set.t) (s2:Interval.Set.t) =
  match Interval.Set.((s1 :> elt list), (s2 :> elt list)) with
    [], _ | _, [] -> Interval.Set.empty
  |  l1, l2 ->
    List.fold_left (fun acc i1 -> 
        List.fold_left (fun acc i2 -> 
            match Interval.cap i1 i2 with 
              None -> acc
            | Some i -> Interval.Set.add i acc
          ) acc l2
      ) Interval.Set.empty l1

let (%&) i s = (Interval.Set.singleton i) &&& s

(* reverses an operation on an interval *)
let irev_op op r = 
  match op with
    Add x -> Interval.{inf = r.inf - x; sup = r.sup - x }
  | Sub x -> (*   
         [a, b( becomes 
         )-b+x, a+x] 
   *)
    Interval.{inf = -r.sup+x+1; sup = -r.inf+x+1 }

(*
Operations without tests can easily be reversed. But doing it value at a time
is too expensive. So we do it with intervals. We only ever get finit intervals as the result
of an operation. The Interval library handles efficient unions that merge/remove duplicates.

For guarded operations 
Consider:
*  acc' = acc + x  if acc < d
    acc in ]-inf, d[     => acc' in ]-inf,d+x[, acc'= acc+x
    acc in [d, +inf[     => acc' in [d, +inf[,  acc'= acc

*  acc' = acc + x  if acc > d
     acc in ]-inf, d]     => acc' in ]-inf,d],    acc'=acc
     acc in ]d, +inf[     => acc' in ]x+d, +inf[  acc'=acc+x

*  acc' = x - acc  if acc < d
     acc in ]-inf, d[     => acc' in ]-d+x,+inf[  acc'=x-acc
     acc in [d, +inf[     => acc' in [d, +inf [  acc'=acc   

*  acc' = x - acc  if acc > d
     acc in ]-inf, d]     => acc' in ]-inf,d]  acc'=acc
     acc in ]d, +inf[     => acc' in ]-inf, -d+x[  acc'=x-acc   

     *)
let map f (s:Interval.Set.t) =
  Interval.Set.( ((s :> elt list)) |> 
                 List.fold_left (fun acc i -> add (f i) acc) empty)
let pp_set fmt (s : Interval.Set.t)=
  let s = (s :> Interval.t list) in
  let open Format in
  fprintf fmt "%a" (pp_print_list ~pp_sep:(fun fmt () -> fprintf fmt "; ") Interval.pp) s

let rev_eval_instr acc (i, cond) =
  match i, cond with
  | op, None -> map (irev_op op) acc
  | Add x as op, Some cmp ->
    let i1, i2 = match cmp with
      | Lt d ->
        (({inf = minf; sup = d+x} %& acc) |> map (irev_op op),
         { inf = d; sup = pinf } %& acc)
      | Gt d -> 
        ({inf = minf; sup = d+1} %& acc, 
         ({inf = d + x + 1; sup = pinf } %& acc) |> map (irev_op op))
    in i1 ||| i2

  | Sub x as op, Some cmp ->
    let i1, i2 = match cmp with
      | Lt d -> 
        (({ inf = -d + x + 1; sup = pinf } %& acc) |> map (irev_op op),
         { inf = d; sup = pinf } %& acc)
      | Gt d ->
        ({ inf = minf; sup = d+1 } %& acc, 
         ({ inf = minf; sup = -d + x } %& acc) |> map (irev_op op))
    in i1 ||| i2


let rev_eval init instrs =
  let init = Interval.(init |> of_int |> Set.singleton) in
  List.fold_left rev_eval_instr init instrs

let rev_eval init instrs =
  let rec loop i l =
    match l with
      [] -> i
    | ins :: ll ->  
      Format.printf "N: %d\n%!" (List.length l);
      loop (rev_eval_instr i ins) ll
  in
  loop  Interval.(init |> of_int |> Set.singleton) instrs

let ilength (s: Interval.Set.t) = 
  List.fold_left (fun acc i -> acc + Interval.length i) 0 Interval.Set.( (s :> elt list))

let pr_list fmt l = Format.fprintf fmt "%s" (String.concat ", " (List.map string_of_int l))

let solve_part1 () =
  let instrs = read_input () in
  let n = eval 2026 instrs in
  Solution.result "%d" n

let solve_part2 () =
  let instrs = read_input () in
  let l = rev_eval 2026 (List.rev instrs) in
  let n = ilength l in
  Solution.result "%d" n