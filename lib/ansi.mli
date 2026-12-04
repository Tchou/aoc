(* Pretty-printing with ANSI escape sequences *)

type color
(** The type of basic colors *)

type rgb = int * int * int
(** The type of rgb colors. This color type only works on xterm256 and similar terminals. *)

type dev
(** The type representing a device *)


val black : color
val red : color
val green : color
val yellow : color
val blue : color
val magenta : color
val cyan : color
val white : color
(** Built-in colors*)

val line : dev
(** The current line *)

val color : dev
(** The current color *)

val screen : dev
(** The whole screen *)

val end_of_screen : dev
(** Portion of screen between the cursor and the end of the last line. *)

val start_of_screen : dev
(** Portion of screen between the cursor and the start of the first line. *)

val cursor : dev
(** The cursor *)

val bg : Format.formatter -> color -> unit
(** Print a background color *)

val fg : Format.formatter -> color -> unit
(** Print a foreground color *)

val bbg : Format.formatter -> color -> unit
(** Print a bright background color *)

val bfg : Format.formatter -> color -> unit
(** Print a bright foreground color *)

val ebg : Format.formatter -> rgb -> unit
(** Extended background color *)

val efg : Format.formatter -> rgb -> unit
(** Extended foreground color *)

val clear : Format.formatter -> dev -> unit
(** Clear the given device *)

val show_cursor : Format.formatter -> unit -> unit
(** Hide the cursor *)

val hide_cursor : Format.formatter -> unit -> unit
(** Show the cursor *)

val move_cursor : Format.formatter -> (int * int) -> unit
(** Move the cursor to the given absolute corrdinates *)

val cursor_position : unit -> int * int
(** Reports the cursor position (CPR) by [(n,m)] where [n] is the row and [m] is the column.
    Positions are 1-based. *)

(** Convenience aliases *)
val printf : ('a, Format.formatter, unit) format -> 'a

val eprintf : ('a, Format.formatter, unit) format -> 'a
val sprintf : ('a, Format.formatter, unit, string) format4 -> 'a
val fprintf : Format.formatter -> ('a, Format.formatter, unit) format -> 'a

val reset : unit -> unit