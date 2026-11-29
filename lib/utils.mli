val int_of_bool : bool -> int
(** [int_of_bool b] is [1] if [b] is [true] and [0] if [b] is [false]*)

val fail : ('a, Format.formatter, unit, 'b) format4 -> 'a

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
  val (<<) : 'a -> 'a * 'a -> bool
  val (<=<) : 'a -> 'a * 'a -> bool
  val (<<=) : 'a -> 'a * 'a -> bool
  val (<=<=) : 'a -> 'a * 'a -> bool
  (** Interval comparison:
      - [x << (a, b)] is [x < a && x < b]
      - [x <=< (a, b)] is [x <= a && x < b]
      - [x <<= (a, b)] is [x < a && x <= b]
      - [x <=<= (a, b)] is [x <= a && x <= b]
  *)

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
  val ( let*&) : 'a option -> ('a -> 'b option) -> 'b option
  val ( let*%) : 'a option -> (unit -> 'a) -> 'a
end

(** Input related functions. *)
module Input :
sig
  val fold_lines : ('a -> string -> 'a) -> 'a -> 'a
  (** [fold_lines ~input f acc] folds over the lines of [input] if specified
      or to the default input channel (see [set_input])..
  *)

  val fold_substrings : int ->
    ('a -> string list -> 'a) -> 'a -> 'a
  (** [fold_substrings ~input n f acc] folds over the lines of [input] if specified
      or to the default input channel (see [set_input]). The line is split into a list [[s1; ..; sk ]] where
      the [si] have length [n] except for [sk] which may be shorter.
  *)

  val fold_scan :     ('a, Scanf.Scanning.scanbuf, 'b, 'c -> 'd, 'a -> 'e, 'e) format6 ->
    ('d -> 'c) -> 'd -> 'd
  (** [fold_scan ~input fmt f acc] folds over the lines of [input] if specified
      or to the default input channel (see [set_input]). Each line is parsed according to [fmt] and the
      results is passed to [f].
  *)

  val fold_fields : char -> ('a -> string list -> 'a) -> 'a -> 'a
  (** [fold_fields c f acc] folds over the [c] separated lines of [input]
      if specified or to the default input channel (see [set_input]).
  *)

  val fold_chars : ('a -> char -> 'a) -> 'a -> 'a
  (** [fold_chars f acc] folds over the characters of [input] if
      specified or to the default input channel (see [set_input]).
  *)

  val fold_uchars : ('a -> Uchar.t -> 'a) -> 'a -> 'a
  (** [fold_chars f acc] folds over the unicode scalar values of [input], if
      specified or to the default input channel (see [set_input]). The input is assumed to be UTF-8 encoded.
  *)

  val read_line : unit -> string
  (** [read_line ()] reads one line of input from [input], if
      specified or to the default input channel (see [set_input]).
  *)

  val read_char : unit -> char
  (** [read_line ()] reads one char of input from [input], if
      specified or to the default input channel (see [set_input]).
  *)

  val list_scan : 
    ('a, Scanf.Scanning.in_channel,'b,'c -> 'd, 'a -> 'e, 'e ) format6 -> 'c -> 'd list 

  val list_lines : (string -> 'a) -> 'a list

  val list_fields : char -> (string list -> 'a) -> 'a list

end
module InputUntil :
sig
  val fold_lines : ('a -> string -> bool*'a) -> 'a -> 'a
  (** [fold_lines ~input f acc] folds over the lines of [input] if specified
      or to the default input channel (see [set_input]). [f] must returns [true] to continue processing the
      input and [false] to stop.
  *)

  val fold_substrings : int ->
    ('a -> string list -> bool*'a) -> 'a -> 'a
  (** [fold_substrings ~input n f acc] folds over the lines of [input] if specified
      or to the default input channel (see [set_input]). The line is split into a list [[s1; ..; sk ]] where
      the [si] have length [n] except for [sk] which may be shorter.
  *)

  val fold_scan : 
    ('a, Scanf.Scanning.scanbuf, 'b, 'c -> bool * 'd, 'a -> 'e, 'e) format6 ->
    ('d -> 'c) -> 'd -> 'd
  (** [fold_scan ~input fmt f acc] folds over the lines of [input] if specified
      or to the default input channel (see [set_input]). Each line is parsed according to [fmt] and the
      results is passed to [f]. [f] must returns [true] to continue processing the
      input and [false] to stop.
  *)

  val fold_fields : char -> ('a -> string list -> bool*'a) -> 'a -> 'a
  (** [fold_fields c f acc] folds over the [c] separated lines of [input] if
        specified or to the default input channel (see [set_input]). [f] must returns [true] to continue
        processing the input and [false] to stop.
  *)

  val fold_chars : ('a -> char -> bool*'a) -> 'a -> 'a
  (** [fold_chars f acc] folds over the characters of [input] if specified or
        [stdin] by default. [f] must returns [true] to continue processing the
        input and [false] to stop.
  *)

  val fold_uchars : ('a -> Uchar.t -> bool*'a) -> 'a -> 'a
  (** [fold_chars f acc] folds over the unicode scalar values of [input], if
      specified or to the default input channel (see [set_input]). The input is assumed to bu UTF-8 encoded.
      [f] must returns [true] to continue processing the input and [false] to stop.
  *)

  val list_scan : 
    ('a, Scanf.Scanning.in_channel,'b,'c -> 'd option, 'a -> 'e, 'e ) format6 -> 'c -> 'd list 

  val list_lines : (string -> 'a option) -> 'a list

  val list_fields : char -> (string list -> 'a option) -> 'a list

end

(** Iterators on the global input *)
module Input2 : sig
  val read_line : unit -> string
  (** [read_line ()] reads one line of text form the global input *)

  val lines : unit -> string Iter.t
  (** [lines ()] returns an iterator over the lines of the global input *)

  val chars : unit -> char Iter.t
  (** [chars ()] returns an iterator over the [char] sequence of the global input *)

  val uchars : unit -> Uchar.t Iter.t
  (** [uchars ()] returns an iterator over the [Uchar.t] sequence of the clobal input *)

  val substrings : int -> string list Iter.t
  (** [substring n] returns an iterator over the lines of the global input. Each line
      is split into substrings of lenght at most [n].
      @raise Invalid_argument if [n <= 0] *)

  val scan : ( 'a,
               Scanf.Scanning.in_channel,
               'b,
               'c -> 'd,
               'a -> 'e,
               'e )
      format6 ->
    'c ->
    'd Iter.t
  (** [scan fmt f] returns an iterator over the lines of the global input. Each
      line is parsed according to the format [fmt]. The collected values are
      passed to [f].
  *)

  val lscan : ( 'a, Scanf.Scanning.in_channel, 'b,
                'a -> 'c,
                'a -> 'd,
                'd )
      format6 ->
    (('a, 'd) Format.Args.t -> 'd) ->
    'c Iter.t
  (** [lscan fmt f] returns an iterator over the lines of the global input. Each
      line is parsed according to the format [fmt]. The collected values are
      passed to [f] as single typed list (@see {Format.Args.t}).
  *)

  val lscan' : 
    ( 'a,
      Scanf.Scanning.in_channel,
      'b,
      'a -> 'c,
      'a -> ([> `Line of ('a, 'd) Format.Args.t ] as 'd),
      'd )
      format6 ->
    'c Iter.t
  val fields : char -> string list Iter.t
  (** [substring c] returns an iterator over the lines of the global input. Each line
      is split into substrings using the [c] as a separator. *)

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

(** Implementation of a graph structure, aka poorman's OCamlGraph. *)
module type GRAPH = sig
  type v
  (** type of vertices *)

  type t
  (** type of the graph *)

  val iter_vertices : t -> (v -> unit) -> unit
  (** [iter_vertices g f] calls [f] on all vertices of [g]. *)

  val iter_succ : t -> v -> (v * int -> unit) -> unit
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

  val dijkstra : ?h:(Graph.v -> int) ->
    ?post:(Graph.v -> unit) -> ?first:bool -> ?all_path:bool -> Graph.t ->
    Graph.v -> Graph.v list -> (Graph.v, int * Graph.v list list) Hashtbl.t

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

  val astar : (module Hashtbl.S with type key = Graph.v) -> h:(Graph.v -> int) -> Graph.t -> Graph.v -> (Graph.v -> bool) -> Graph.v list
  (**
      Simpler version of the above, for implicit graphs where one cannot enumerate
      the possible targets.

  *)

  val floyd_warshall : Graph.t -> (Graph.v * Graph.v, int) Hashtbl.t
  (** [floyd_warshall g] returns the shortest distance between any
      two vertices of [g].
  *)

  val reverse_floyd_warshall : Graph.t ->
    (Graph.v * Graph.v, int) Hashtbl.t ->
    (Graph.v * Graph.v, Graph.v option array) Hashtbl.t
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