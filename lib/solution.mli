exception Error of string
val mode : unit -> string

(** The signature of a solution module *)
module type S = sig 
  val modes : string list
  val solve_part1 : unit -> unit
  val solve_part2 : unit -> unit
end

module Default : S

val run : string array -> unit

val set_input : in_channel -> unit
val get_input : unit -> in_channel

val printf : ('a, Format.formatter, unit) format -> 'a

(**/*)
(* Internal function used in template/dune *)
val register : string -> string -> (module S) -> unit
