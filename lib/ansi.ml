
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
let private_stdin = Scanf.Scanning.from_channel (Unix.(in_channel_of_descr stdin))
let private_stdout = Format.formatter_of_out_channel (Unix.(out_channel_of_descr stdout))
let private_stderr = Format.formatter_of_out_channel (Unix.(out_channel_of_descr stderr))

let cursor_position () =
  let open Unix in
  if isatty stdin && isatty stdout then begin
    let old = tcgetattr stdin in
    tcsetattr stdin TCSANOW
      { old with c_echo = false; c_icanon = false; c_vmin = 0; c_vtime = 5 };
    Fun.protect ~finally:(fun () -> tcsetattr stdin TCSANOW old) (fun () ->
        Format.fprintf private_stderr "\x1b[6n%!";
        Scanf.bscanf private_stdin "\x1b[%d;%dR" (fun r c -> r, c))
  end 
  else (0, 0)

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

type rgb = int * int * int

let rgb (r, g, b) = (r land 255, g land 255, b land 255)
let prgb fmt (r, g, b) = Format.fprintf fmt "%d;%d;%d" r g b
let per fmt s rgb = Format.fprintf fmt "\x1b[%s;%am" s prgb rgb

let efg fmt c = per fmt "38;2" c
let ebg fmt c = per fmt "48;2" c