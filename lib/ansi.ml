
let printf = Format.printf
let sprintf = Format.asprintf
let eprintf = Format.eprintf
let fprintf = Format.fprintf

type color = int
let black = 30
let red = 31
let green = 32
let yellow = 33
let blue = 34
let magenta = 35
let cyan = 36
let white = 37

type dev = string
let cursor = "1;1H"
let screen  = "2J"
let end_of_screen = "0J"
let start_of_screen = "1J"
let line = "2K"
let color = "0m"
let stop_char = "HJKmhl"

let avoid_ansi oc =
  let in_sequence = ref false in
  let rec f s i len =
    if len > 0 then begin
      let c = s.[i] in
      let inside = !in_sequence in
      let () =
        if inside then (
          if String.index_opt stop_char c |> Option.is_some
          then in_sequence := false)
        else (
          if c = '\x1b' then in_sequence := true 
          else output_char oc c)
      in
      f s (i+1) (len -1)
    end
  in f
let flusher oc = (fun () -> flush oc)

let reset () =
  flush stdout;
  flush stderr;
  if not (Unix.isatty Unix.stdout) then
    Format.pp_set_formatter_output_functions
      Format.std_formatter
      (avoid_ansi stdout)
      (flusher stdout);
  if not (Unix.isatty Unix.stderr) then
    Format.pp_set_formatter_output_functions
      Format.err_formatter
      (avoid_ansi stderr)
      (flusher stderr)

let () = reset ()
let show_cursor fmt () = Format.fprintf fmt "\x1b[?25h"
let hide_cursor fmt () = Format.fprintf fmt "\x1b[?25l"
let move_cursor fmt (i, j) = Format.fprintf fmt "\x1b[%d;%dH" i j
let clear fmt s = Format.fprintf fmt "\x1b[%s" s
let pr fmt d = Format.fprintf fmt "\x1b[%dm" d
let fg fmt d = pr fmt d
let bg fmt d = pr fmt (d + 10)
let bfg fmt d = pr fmt (d + 60)
let bbg fmt d = pr fmt (d + 70)

