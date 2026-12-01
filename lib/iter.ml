type 'a t = 
    Persistent of { f : ('a -> unit) -> unit }
  | Ephemeral of { mutable f : ('a -> unit) -> unit }

let is_persistent = function Persistent _ -> true | _ -> false
exception Break
exception Continue
exception EphemeralReused

let empty = Persistent{f = fun _ -> () }
let break () = raise_notrace Break
let continue () = raise_notrace Continue
let reused_error _ = raise EphemeralReused

(* The main function that runs an iterator. 
   It wraps its callback to handle continue *)

let unsafe_run it cb =
  match it with
    Persistent { f } -> f cb
  | Ephemeral r ->
    let f = r.f in
    r.f <- reused_error;
    f cb
let run it cb =
  let cb x = try cb x with Continue -> () in
  unsafe_run it cb

(* Provides a custom break () function that can be called within the given body 
*)
let with_break_ body =
  let exception Break_ in
  try body (fun () -> raise_notrace Break_) with Break_ -> ()

(* protects f from a break exception raised by f. The appropriate
   surrounding iterator is signaled with the custom break_ *)
let breakable f body =
  with_break_ (fun break_ ->
      body (fun x -> match f x with y -> y | exception Break -> break_ ()))

let update_f it f =
  match it with
    Ephemeral _ -> Ephemeral { f }
  | Persistent _ -> Persistent { f }

let iter f it = breakable f (fun g -> run it g)

let unsafe_fold f init it =
  let acc = ref init in
  unsafe_run it (fun x -> acc := f !acc x);
  !acc

let fold f (init : 'b) (it : 'a t) =
  let acc = ref init in
  iter (fun x -> acc := f !acc x) it;
  !acc

let fold_while f init it =
  let acc = ref init in
  iter (fun x ->
      let b, a = f !acc x in
      acc := a;
      if not b then break ()) it;
  !acc
let map f it =
  update_f it (fun g -> 
      breakable f (fun f -> run it (fun x -> g (f x))))

let filter p it =
  update_f it (fun g -> 
      breakable p (fun p -> run it (fun x -> if p x then g x)))

let filter_map f it =
  update_f it (fun g ->
      breakable f (fun f ->
          run it (fun x -> match f x with Some v -> g v | None -> ())))

let enum it =
  update_f it (fun g -> 
      let i = ref ~-1 in
      run it (fun x -> incr i; g (!i, x)))
let mapi f it = 
  map (fun (x, y) -> f x y) (enum it)

let p_iter iter l =
  Persistent{ f = (fun f -> iter f l) }
let e_iter iter l =
  Ephemeral{ f = (fun f -> iter f l)}

let of_iter = e_iter
let list l = p_iter List.iter l
let ilist l = list l |> enum
let array a = p_iter Array.iter a
let iarray a = array a |> enum
let string s = p_iter String.iter s
let istring s = string s |> enum
let bytes b = p_iter Bytes.iter b
let ibytes b = bytes b |> enum
let seq s = e_iter Seq.iter s
let iseq s = seq s |> enum
let items h =
  p_iter (fun f -> Hashtbl.iter (fun k v -> f (k,v))) h

let keys h =
  p_iter (fun f -> Hashtbl.iter (fun k _ -> f k)) h

let values h =
  p_iter (fun f -> Hashtbl.iter (fun _ v -> f v)) h
let option o = p_iter Option.iter o

let fun_ ?(persistent=false) f =
  if persistent then Persistent{f}
  else Ephemeral{f}

let count it =
  let c = ref 0 in
  unsafe_run it (fun _ -> incr c);
  !c

let count_if p it =
  let c = ref 0 in
  iter (fun x -> if p x then incr c) it ;
  !c

module type NUM = 
sig
  type t
  val zero : t 
  val one : t
  val minus_one : t
  val add : t -> t -> t 
  val mul : t -> t -> t
  val compare : t -> t -> int
end

let int : (module NUM with type t = int) = (module Int)
let int64 : (module NUM with type t = int64) = (module Int64)
let int32 : (module NUM with type t = int32) = (module Int32)
let float : (module NUM with type t = float) = (module Float)
let zarith : (module NUM with type t = Z.t) = (module Z)

let sum (type a) (module M : NUM with type t = a) it =
  unsafe_fold M.add M.zero it

let prod (type a) (module M : NUM with type t = a) it =
  unsafe_fold M.mul M.one it

let cmp_opt cmp compare acc x =
  match acc with
    None -> Some x
  | Some w -> if cmp (compare x w) 0 then Some x else acc

let comp_opt comp ?(compare=compare) it =
  unsafe_fold (cmp_opt comp compare) None it
let max_opt ?compare = comp_opt (>) ?compare
let min_opt ?compare = comp_opt (<) ?compare
let last_max_opt ?compare = comp_opt (>=) ?compare
let last_min_opt ?compare = comp_opt (<=) ?compare

let fail msg = 
  Format.kasprintf 
    (fun s -> failwith ( __MODULE__ ^ "." ^ s)) msg

let unopt name (f : ?compare:('a -> 'a -> int) -> 'a t -> 'a option) ?compare it =
  match f ?compare it with
    Some v -> v
  | None -> fail "%s" name

let max_ ?compare = unopt "max" max_opt ?compare
let min_ ?compare = unopt "min" min_opt ?compare 
let last_max ?compare = unopt "last_max" max_opt ?compare
let last_min ?compare = unopt "last_min" min_opt ?compare 

let range (type a) (module M : NUM with type t = a)
    ?(start=M.zero) ?(step=M.one) stop =
  let step_sign = M.compare step M.zero in
  let in_range = if step_sign = 0 then invalid_arg "null step"
    else if step_sign > 0 then (fun x -> M.compare x stop < 0)
    else (fun x -> M.compare x stop > 0)
  in
  fun_ ~persistent:true
    (fun f ->
       let rec loop i =
         if in_range i then
           let () = f i in
           let ni = M.add i step in
           let dir = M.compare ni i in
           if dir > 0 && step_sign > 0 || dir < 0 && step_sign < 0 then 
             loop ni (* else overflow, we stop *)
       in
       loop start)


let iteri f it = 
  let c = ref 0 in
  iter (fun x -> f !c x; incr c) it

let first (type a) (it : a t) =
  let exception Found of a in
  try
    unsafe_run it (fun x -> raise_notrace (Found x));
    fail "first"
  with Found v -> v

let take n it =
  if n <= 0 then empty
  else
    update_f it (fun g ->
        with_break_ (fun stop ->
            let i = ref 0 in
            unsafe_run it (fun x -> g x; incr i; if !i >= n then stop ())))

let to_list_rev_len it =
  let acc = ref [] in
  let len = ref 0 in
  unsafe_run it (fun x -> 
      acc := x :: !acc; incr len);
  !acc, !len

let to_list_rev it = 
  let a, _ = to_list_rev_len it in a

let to_list it =
  List.rev (to_list_rev it)

let to_seq (type a) (it : a t) : a Seq.t =
  let open Effect in
  let open Effect.Deep in
  let type _ t += Yield : a -> unit t in
  let exception Cancel in
  (* Needlessly complicated because of 
     https://github.com/ocaml/ocaml/pull/14580
  *)
  fun () ->
    match iter (fun x -> perform (Yield x)) it with
    | () -> Seq.Nil
    | effect (Yield x), k ->
      let used = ref false in
      let next () = used := true; continue k () in
      Gc.finalise (fun _ ->
          if not !used then begin
            used := true;
            match discontinue k Cancel with
            | exception Cancel -> ()
            | _ -> assert false
            | exception _ -> assert false
            | effect _, _ -> assert false
          end) next;
      Seq.Cons (x, next)
let to_array it =
  let lr, len = to_list_rev_len it in
  match lr with
    [] -> [||]
  | x :: _ ->
    let a = Array.make len x in
    let l = ref lr in
    for i = len - 1 downto 0 do
      a.(i) <- List.hd !l;
      l := List.tl !l;
    done;
    a
let to_string it =
  let b = Buffer.create 16 in
  unsafe_run it (Buffer.add_char b);
  Buffer.contents b
let to_bytes it = Bytes.of_string (to_string it)


(* Heap's algorithm. Warning the underlying order 
   is in some arbitrary order after the last permutation
*)
let swap a i j =
  let tmp = a.(i) in
  a.(i) <- a.(j);
  a.(j) <- tmp

let rec perm_aux k f a =
  if k <= 0 then ()
  else if k = 1 then
    f (Array.to_list a)
  else begin
    perm_aux (k-1) f a ;
    for i = 0 to k - 2 do
      if k land 1 = 0 then
        swap a i (k-1)
      else
        swap a 0 (k-1);
      perm_aux (k-1) f a ;
    done
  end
let perm it =
  let a = to_array it in
  p_iter (fun f a -> perm_aux (Array.length a) f (Array.copy a)) a

let powerset it =
  let a = to_array it in
  let len = Array.length a in
  let rec loop_bits i z acc =
    if i < 0 then acc
    else
      let acc =
        if Z.testbit z i then 
          a.(i) ::acc
        else acc 
      in
      loop_bits (i-1) z acc 
  in
  let rec loop f z =
    if Z.numbits z <= len then begin
      f (loop_bits (len-1) z []);
      loop f (Z.succ z)
    end
  in
  p_iter loop Z.zero

let persist it =
  if is_persistent it then it
  else
    let s = Seq.memoize (to_seq it) in
    fun_ ~persistent:true (fun f -> Seq.iter f s)
let product it1 it2 =
  let t1 = to_array it1 in
  let t2 = to_array it2 in
  let loop f () =
    for i = 0 to Array.length t1 - 1 do
      let a = t1.(i) in
      for j = 0 to Array.length t2 - 1 do 
        let b = t2.(j) in
        f (a, b);
      done;
    done
  in
  p_iter loop ()
  
let pairs ?(sym=true) ?(refl=true) it =
  let a = to_array it in
  let last = Array.length a - 1 in
  let loop f () = 
    for i = 0 to last do
      let ai = a.(i) in
      for j = if sym then 0 else i to last do 
        if i <> j || refl then f (ai, a.(j))
      done
    done
  in 
  p_iter loop ()

let exists p it =
  let r = ref false in
  iter (fun x -> if p x then (r := true; break ())) it;
  !r

let forall p it = not (exists (Fun.negate p) it)

let sort ?(unique=false) ?(compare=compare) it =
  let l = to_list_rev it in
  (if unique then List.sort_uniq compare l 
   else List.sort compare l) |> list

let find_map f it =
  let r = ref None in
  iter (fun x -> match f x with 
      | None -> ()
      | Some _ as v -> r := v; break () ) it;
  !r

let find_opt f it = find_map (fun x -> if f x then Some x else None) it
let find f it =
  match find_opt f it with
    None -> raise Not_found
  | Some  v -> v

let (++) it1 it2 =
  let f g = unsafe_run it1 g;unsafe_run it2 g in
  if is_persistent it1 && is_persistent it2
  then Persistent{f}
  else Ephemeral{f}

let cons x it = update_f it (fun g -> g x; unsafe_run it g)
let snoc it x = update_f it (fun g -> unsafe_run it g; g x)

let cycle it =
  let it = persist it in
  fun_ ~persistent:true (fun g ->
      let rec loop () =
        let seen = ref false in
        unsafe_run it (fun x -> seen := true; g x);
        if !seen then loop ()
      in
      loop ())
let iter_input ?(stop : ('a -> bool) option) read f =
  let do_stop = match stop with None -> (Fun.const false) | Some f -> f in 
  let ic = Solution.input () in
  let rec loop () =
    match read ic with
      s -> if do_stop s then () else (f s; loop ())
    | exception End_of_file -> ()
  in 
  loop ()
let iter_uchar f =
  let ic = Solution.input () in
  let buff = Bytes.create 4 in
  let rec loop () =
    let c0 = input_char ic in
    let n = Uchar.utf_8_decode_length_of_byte c0 in
    if n = 0 then failwith (Printf.sprintf "Invalid unicode byte: 0x%x" (Char.code c0))
    else if n = 1 then f (Uchar.of_char c0)
    else begin
      Bytes.set buff 0 c0; 
      if n >= 2 then Bytes.set buff 1 (input_char ic);
      if n >= 3 then Bytes.set buff 2 (input_char ic);
      if n >= 4 then Bytes.set buff 3 (input_char ic);
      f (Bytes.get_utf_8_uchar buff 0 |> Uchar.utf_decode_uchar);
    end;
    loop ()
  in 
  try loop () with End_of_file -> ()

module A = struct
  type _ t = 
    [] : unit t
  | (::) : 'a * 'b t -> ('a -> 'b) t

  let rec of_args : type a. (a, unit) Format.Args.t -> a t =
    function
      Format.Args.[] -> []
    | Format.Args.(x :: r) -> x :: of_args r
end

module In = struct

  let line () = 
    Solution.input () |> input_line
  let char () = Solution.input () |> input_char

  let lines ?stop () = fun_ (iter_input ?stop input_line)
  let chars () = fun_ (iter_input input_char) 
  let uchars () = fun_ iter_uchar

  let split_string n s =
    let len = String.length s in
    let[@tail_mod_cons] rec loop i =
      if i >= len then [] 
      else
        let i' = min len (i + n) in
        let slen = i' - i in
        let ss = String.sub s i slen in
        ss :: loop i'
    in loop 0 

  let substrings ?stop n =
    if n <= 0 then invalid_arg "In.substrings";
    lines ?stop () |> map (split_string n)

  let scan ?stop fmt f = 
    lines ?stop () |> map (fun s -> Scanf.sscanf s fmt f)


  let lscan ?stop fmt =
    lines ?stop () |> map (fun s ->
        let r = ref None in
        Scan.ls s fmt (fun x -> r := Some x);
        Option.get !r |> A.of_args
      )


  let fields ?stop c = 
    lines ?stop () |> map (String.split_on_char c)

end
