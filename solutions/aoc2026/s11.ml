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
let (|%) o1 o2 = 
  match o1, o2 with
    None, None -> Interval.Set.empty
  | (Some i, None) | (None, Some i) -> Interval.Set.singleton i
  | Some i1, Some i2 -> Interval.Set.(add i1 (add i2 empty))

let (&%) = Interval.cap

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


let rev_eval_instr acc (i, cond) =
  match i, cond with
  | op, None -> irev_op op acc |> Interval.Set.singleton
  | Add x as op, Some cmp ->
    let (i1, i2) : (Interval.t option * Interval.t option)= match cmp with
      | Lt d ->
        (({inf = minf; sup = d+x} &% acc) |> Option.map (irev_op op),
         { inf = d; sup = pinf } &% acc)
      | Gt d -> 
        ({inf = minf; sup = d+1} &% acc, 
         ({inf = d + x + 1; sup = pinf } &% acc) |> Option.map (irev_op op))
    in i1 |% i2

  | Sub x as op, Some cmp ->
    let i1, i2 = match cmp with
      | Lt d -> 
        (({ inf = -d + x + 1; sup = pinf } &% acc) |> Option.map (irev_op op),
         { inf = d; sup = pinf } &% acc)
      | Gt d ->
        ({ inf = minf; sup = d+1 } &% acc, 
         ({ inf = minf; sup = -d + x } &% acc) |> Option.map (irev_op op))
    in i1 |% i2

let ilength (s: Interval.Set.t) = 
  List.fold_left (fun acc i -> acc + Interval.length i) 0 Interval.Set.( (s :> elt list))

let count_eval init instrs =
  let rec loop iset li  =
    match li with
      [] -> ilength iset
    | ins :: lli ->
      match Interval.Set.extract iset with 
        None -> 0
      | Some (inter, others) ->
        let ri = rev_eval_instr  inter ins in
        loop ri lli + loop others li
  in
  loop Interval.(of_int init |> Set.singleton) instrs




let pr_list fmt l = Format.fprintf fmt "%s" (String.concat ", " (List.map string_of_int l))

let solve_part1 () =
  let instrs = read_input () in
  let n = eval 2026 instrs in
  Solution.result "%d" n

let solve_part2 () =
  let instrs = read_input () in
  let n = count_eval 2026 (List.rev instrs) in
  Solution.result "%d" n