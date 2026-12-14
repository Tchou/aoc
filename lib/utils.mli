val int_of_bool : bool -> int
(** [int_of_bool b] is [1] if [b] is [true] and [0] if [b] is [false]*)

val fail : ('a, Format.formatter, unit, 'b) format4 -> 'a

module PolyHash : sig
  val hash : 'a -> int
  val equal : 'a -> 'a -> bool
end
module List :
sig
  include module type of List
  val insert_sorted : ?topk:int -> ('a -> 'a -> int) -> 'a -> 'a list -> 'a list
end

module String :
sig
  include module type of String
  val mem : char -> string -> bool

  val join : string -> string array -> string

  val explode : string -> char list
  val explode_array : string -> char array
  val implode : char list -> string
  val implode_array : char array -> string
  val compare_from : string -> int -> string -> int
  (** [compare_from s i p] is equivalent to
      [String.(compare (sub s i (min (length p) (length s - i)) p)]
      but does not allocate intermediary strings.
  *)

  val remove_prefix : prefix:string -> string -> string
  val remove_suffix : suffix:string -> string -> string

end
module Hashtbl :
sig
  include module type of Hashtbl
  module Make (H : HashedType) : sig
    include Hashtbl.S with type key = H.t
    val update : 'a t -> key -> ('a option -> 'a option) -> unit
  end
  val update : ('a,'b) t -> 'a -> ('b option -> 'b option) -> unit

end
module Syntax :
sig

  val ( .$[] ) : Bytes.t -> int -> char
  (** [b.$[i]] is [Bytes.get b i]. *)

  val ( .$[]<- ) : Bytes.t -> int -> char -> unit
  (** [b.$[i]<- c] is [Bytes.set b i c]. *)

  val ( .%{} ) : ('a, 'b) Hashtbl.t -> 'a -> 'b
  (** [h.%{k}] is [Hashtbl.find h k]. *)

  val ( .%?{} ) : ('a, 'b) Hashtbl.t -> 'a -> 'b option
  (** [h.%?{k}] is [Hashtbl.find_opt h k]. *)

  val ( .%{}<-) : ('a, 'b) Hashtbl.t -> 'a -> 'b -> unit
  (** [h.%{k}<- v] is [Hashtbl.replace h k v]. *)

  val ( %? ) : ('a, 'b) Hashtbl.t -> 'a -> bool
  (** [h %? k] is [Hashtbl.mem h k]. *)

  val ( %- ) : ('a, 'b) Hashtbl.t -> 'a -> unit
  (** [h %- k] is [Hashtbl.remove h k]. *)

  val ( %+ ) : ('a, unit) Hashtbl.t -> 'a -> unit
  (** [h %+ k] is [Hashtbl.replace h k ()], to use [h] as a [Hashset]. *)

  val ( ~% ) : ('a* 'b) list -> ('a, 'b) Hashtbl.t
  (** [ ~% l] creates a fresh Hashtbl.t from the bindings listed in [l]. *)

  val ( or ) : 'a option -> 'a -> 'a
  (** [ a or b ] is [v] if [a] is [Some v] and [b] if [a] is [None]. *)

  val ( let*|) : 'a option -> (unit -> 'a option) -> 'a option
  (** [let*| () = o in e] is [o] if [o <> None] and [e] otherwise *)

  val ( let*&) : 'a option -> ('a -> 'b option) -> 'b option
  (** [let*& x = e1 in e2] is [Option.bind e1 (fun x -> e2)], that
      is [None] if [e1] is [None] and [e2] if [e1] is [Some x]. *)

  val ( let*%) : 'a option -> (unit -> 'a) -> 'a
  (** [let*% () = o1 in e2] is [x] if [e1] is [Some x]
      or [e2] if [e1] is [None]*)

  val ( let@ ) : 'a Iter.t -> ('a -> unit) -> unit
  (** [let@ x = e1 in e2] is [e1 |> Iter.iter (fun x -> e2)]. *)

  val ( and@ ) : 'a Iter.t -> 'b Iter.t -> ('a * 'b) Iter.t
  (** [and@] is [Iter.product]. Therefore:
      {[
        let@ x = e1
        and@ y = e2 in
        e3
      ]} is [Iter.product e1 e2 |> Iter.iter (fun (x, y) -> e3)]*)
end

(** Ainsi escape sequences, mainly for pretty-printing. *)
module Ansi : module type of Ansi

(** Some comparison functions, built on top of Stdlib.compare. *)
module Cmp :
sig
  val fst : ?rev:bool -> 'a * 'b -> 'a * 'b -> int
  (* [fst x y] compares the first component of [x] and [y] and
     ignores the second.
     If [rev] is [true] (default [false]), reverse the comparison.
  *)
  val snd : ?rev:bool -> 'a * 'b -> 'a * 'b -> int
  (* [snd x y] compares the second component of [x] and [y] and
     ignores the first.
     If [rev] is [true] (default [false]), reverse the comparison.
  *)

  val lex: ?rev:bool -> ('a -> 'a -> int) list -> 'a -> 'a -> int
  (* [lex l] is the lexicographic order made of individual orders
     in [l]. If [l] is empty, it is the constant function [0].
     If [rev] is [true] (default [false]), reverse the comparison.
  *)

end

(** Timing functions. *)
module Time : sig
  val time : ('a -> 'b) -> 'a -> ('b * float)
  (** [time f arg] computes [f args] and returns a pair
      of its result and its execution time, in miliseconds.
  *)
end

(** Math functions. *)
module type Num = sig
  type t
  val to_string : t -> string
  val zero : t
  val succ : t -> t
  val neg : t -> t
  val add : t -> t -> t
  val sub : t -> t -> t
  val mul : t -> t -> t
  val rem : t -> t -> t
  val div : t -> t -> t
  val compare : t -> t -> int
end

module type MATH = sig
  type t
  val gcd : t -> t  -> t
  (** [gcd a b] computes the greatest common divisor of [a] and [b]. *)

  val egcd : t  -> t  -> t  * t  * t
  (** [egcd a b] returns [(x, y , gcd(a, b))] where [x] and [y] are
      coefficients of Bézout's identity : ax+by = gcd(a, b)
  *)

  val lcm : t  -> t  -> t
  (** [lcm a b] computes the lowest common multiple of [a] and [b]. *)

  val solve_crt : (t  * t ) list -> t  * t
  (**
     [solve_crt [(a1, n1); ... ; (ak, nk)]] solves the system of equations:
     x ≡ a1  (mod n1)
     ...
     x ≡ ak  (mod nk)
     The resulst is a pair [(a, n)] such that x = [a] + k[n].
     @raise Failure if the input list is empty
     @raise Invalid_argument if some of the [ni] are not co-prime
  *)

  val pow : t -> int -> t
  (** [pow a b] returns the [b]th power of [a]. *)
end
module MathGen (N : Num) : MATH with type t = N.t
module Math : MATH with type t = int

module type Field = sig
  type t
  val zero : t
  val one : t
  val add : t -> t -> t
  val sub : t -> t -> t
  val mul : t -> t -> t
  val div : t -> t -> t
  val neg : t -> t
  val compare : t -> t -> int
end
module GaussJordanGen(E : sig
    include Field
    val is_zero : t -> bool
    val inv : t -> t end
                     ) : sig
  val solve : ?nrhs:int -> E.t array array -> unit
end
module GaussJordan(E : Field) : sig
  val solve : ?nrhs:int -> E.t array array -> unit
end


(** Implementation of a graph structure, aka poorman's OCamlGraph. *)
module type GRAPH = sig
  module V : Hashtbl.HashedType
  (** type of vertices *)

  type t
  (** type of the graph *)

  val iter_vertices : t -> (V.t -> unit) -> unit
  (** [iter_vertices g f] calls [f] on all vertices of [g]. *)

  val iter_succ : t -> V.t -> (V.t -> int -> unit) -> unit
  (** [iter_succ g v f] calls [f] on all successors of [v] together with their
      distance from [v].*)

end
module Pqueue(X : sig type t val compare : t -> t -> int end) : sig

  type t
  val create : int -> t
  val is_empty : t -> bool
  val length : t -> int
  val add : t -> X.t -> unit
  val minimum : t -> X.t
  val remove_min : t -> X.t
end

module GraphAlgo (Graph : GRAPH) : sig

  module HV : Hashtbl.S with type key = Graph.V.t
  module HV2 : Hashtbl.S with type key = Graph.V.(t * t)

  val dijkstra : ?h:(Graph.V.t -> int) ->
    ?post:(Graph.V.t -> unit) -> ?first:bool -> ?all_path:bool -> Graph.t ->
    Graph.V.t -> Graph.V.t list -> (int * Graph.V.t list list) HV.t
  (** [dijsktra g src is_target] computes the shortest path
      from [src] to all other vertices for which [is_target] returns true.
      The result is given
      as a table [tbl] from vertices [v] to pairs [d, path_list ] where
      [d] is the distance from [src] to [v] and [path_list] is the
      list of sequence of vertices of cost [d] to follow to
      reach [v] from [src].
      If given, [h] is a heuristic function (as in the A* algorithm)
      If [first] is true (default to false) the algorithm stops at the
      first found target.
      If [all_path] is true, (default to false) the algorithm tracks all the
      equivalently good path to each exit (otherwise, [path_list] is a singleton)
  *)

  val astar_full : h:(Graph.V.t -> int) -> Graph.t -> Graph.V.t -> (Graph.V.t -> bool) -> int * Graph.V.t list

  val astar : h:(Graph.V.t -> int) -> Graph.t -> Graph.V.t -> (Graph.V.t -> bool) -> Graph.V.t list
  (**
      Simpler version of the above, for implicit graphs where one cannot enumerate
      the possible targets.

  *)

  val floyd_warshall : Graph.t -> int HV2.t
  (** [floyd_warshall g] returns the shortest distance between any
      two vertices of [g].
  *)

  val reverse_floyd_warshall : Graph.t ->
    int HV2.t ->
    (Graph.V.t option array) HV2.t
    (** [reverse_floyd_warshall g dtable] returns a table
        such that each pair [v,w] in [dtable] is associated
        to an array [t] which is:
        - the empty array if [v,w] are neighbours
        - an array [| o0; o1; ...; on |] where
          [oi] is [Some v'] if [v'] is a vertex at distance
          [i] on the path from [v] to [w] and [None] if there
            is no such vertex at this distance.
    *)
end

module Interval : sig
  type t = { inf : int; sup : int }
  (** The interval (inf, sup(  *)

  val pp : Format.formatter -> t -> unit

  val of_int : int -> t
  val length : t -> int
  val make_length : int -> int -> t
  val make : int -> int -> t
  val make_inc : int -> int -> t
  val add : t -> int -> t
  val compare : t -> t -> int

  val cap : t -> t -> t option
  val cup : t -> t -> t list
  val diff : t -> t -> t list
  val mem : int -> t -> bool
  module Set : sig
    type elt = t
    type t = private elt list
    val of_list : elt list -> t
    val empty : t
    val singleton : elt -> t
    val add : elt -> t -> t
    val cup : t -> t -> t
    val mem : int -> t -> bool
    val extract : t -> (elt * t) option
  end

end
module Solution : module type of Solution

module Grid : module type of Grid


module Dll : sig
  type 'a t

  val singleton : 'a -> 'a t
  val next : 'a t -> 'a t
  val prev : 'a t -> 'a t
  val forward : int -> 'a t -> 'a t
  val backward : int -> 'a t -> 'a t
  val iter : ('a t -> unit) -> 'a t -> unit
  val peek : 'a t -> 'a
  val insert_before : 'a t -> 'a -> 'a t
  val insert_after : 'a t -> 'a -> 'a t
  val pop : 'a t -> 'a * 'a t
end

module Misc :
sig
  val find_cycle : ('a -> 'a -> bool) -> ('a -> 'a) -> 'a -> int * int * 'a
  (** Brent's cycle detection algorithm. [find_cycle equal f x0] returns the
        triple [(lam, mu, x)], where [lam] is the cycle length [mu] the first
        position this cycle starts and [x] is the value of the function at that
        position.
  *)

end

module Dynarray :
sig
  type 'a t

  val create : int -> 'a t

  val length : 'a t -> int

  val push : 'a t -> 'a -> unit

  val pop : 'a t -> 'a

  val get : 'a t -> int -> 'a

  val set : 'a t -> int -> 'a -> unit

  val iter : ('a -> unit) -> 'a t -> unit

  val fold_left : ('b -> 'a -> 'b) -> 'b -> 'a t -> 'b


end

module Iter = Iter
module Input2 = Iter.In
module A = Iter.A
