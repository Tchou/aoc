(**
   [ls s fmt f] works as Scanf.sscanf but the continuation
   is given an Format.Args.t as argument. The continuation takes
   only one argument (the typed list of scanned values).
*)

val ls :
  string ->
  ('a, Scanf.Scanning.in_channel, 'b, 'a -> 'c, 'a -> 'd, 'd) format6 ->
  (('a, 'd) Format.Args.t -> 'd) -> 'c
