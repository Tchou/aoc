exception Error of string

val input : unit -> in_channel
(** Get the current input *)

val result : ('a, Format.formatter, unit) format -> 'a
(** Write a solution *)

(** The signature of a solution module *)
module type S = sig 
  val modes : unit -> string list
  val add_mode : string -> (unit -> bool)
  val solve_part1 : unit -> unit
  val solve_part2 : unit -> unit
end

module Default : S

val run : string array -> unit


(**/*)
(* Internal function used in solutions/template/dune *)
val register : string -> string -> (module S) -> unit
