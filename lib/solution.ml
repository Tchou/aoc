open Effect
open Effect.Deep

exception Error of string

type _ Effect.t += 
    GetInput : in_channel Effect.t
  | GetMode : string Effect.t
let input () =
  try perform GetInput with
    Unhandled GetInput -> stdin

let get_mode () = 
  try perform GetMode with
    Unhandled GetMode -> 
    raise @@ Error "Solution.mode called outside of Solution.exec"

let table = Hashtbl.create 16
let add (n : string list) (solve : unit -> unit) = Hashtbl.replace table n solve
let get (n : string list) = Hashtbl.find_opt table n
let list () = table |> Hashtbl.to_seq_keys |> List.of_seq |> List.sort compare

module type S = sig 
  val modes : unit -> string list
  val add_mode : string -> (unit -> bool)
  val solve_part1 : unit -> unit
  val solve_part2 : unit -> unit
end
let not_implemented i =
  Ansi.(printf "%a%aSOLUTION %d IS NOT IMPLEMENTED%a"
          bbg red bfg white i clear color
       )
module Default : S = struct
  let modes, add_mode = 
    let m = ref [ ] in
    (fun () -> !m), 
    (fun s -> (m := s :: !m); (fun () -> get_mode () = s))
  let solve_part1 () = not_implemented 1
  let solve_part2 () = not_implemented 2
end

let register prefix name (module S : S) =
  let modes =
    List.filter ((<>) "default") (S.modes ())
    |> List.sort_uniq String.compare
  in
  let modes = [] :: List.map (fun s -> [ s ]) modes in
  List.iter (fun m -> 
      add ([prefix; name; "1" ] @ m) S.solve_part1;
      add ([prefix; name; "2" ] @ m) S.solve_part2
    ) modes
let default_prefix =
  let open Unix in
  let tm = gmtime (gettimeofday ()) in
  "aoc" ^ (string_of_int (1900 + tm.tm_year))

let color_time t =
  let open Ansi in
  if t < 10. then green else if t < 100. then cyan else
  if t < 1000. then yellow else red


let buffer = Buffer.create 16
let bfmt = Format.formatter_of_buffer buffer
let result x = Format.fprintf bfmt x

let mode, set_mode = 
  let m = ref "default" in
  (fun () -> !m), (fun s -> m := s) 

let exec l =
  Ansi.reset ();
  let variant = match l with
      [ _; _; _; v] -> v
    | _ -> "default"
  in
  match get l with
    Some f ->
    let s = String.(concat " " l) in
    let prompt = Format.sprintf "%s, answer: " s in
    let blank = String.make (String.length prompt) ' ' in
    let () = Format.pp_print_flush bfmt () in
    let () = Buffer.clear buffer in
    let t0 = Unix.gettimeofday () in
    let () = try f () with effect GetMode, k -> continue k variant in
    let t1 = Unix.gettimeofday () in
    let t = 1000. *. (t1 -. t0) in
    let col = color_time t in
    Ansi.(printf "%a%s%a" bfg yellow prompt clear color);
    let () = Format.pp_print_flush bfmt () in
    let () = match Buffer.contents buffer |> String.split_on_char '\n' with
        [] -> Ansi.printf "\n"
      | p :: rest ->
        Ansi.(printf "%a%s%a\n%!" fg green p clear color);
        rest |> List.iter (fun s -> Ansi.(printf "%s%a%s%a\n%!" blank fg green s clear color))
    in
    Buffer.clear buffer;
    Ansi.(printf "%a%s, time:   %a%fms%a\n%!" bfg yellow s bfg col t clear color)

  | None -> raise (Error String.(concat " " ("Invalid solution name:" :: l)))

let is_digit s = Option.is_some (int_of_string_opt s)
let exec_dir prefix dir =
  let entries = Sys.readdir dir 
    |> Array.to_list
    |> List.filter_map int_of_string_opt
    |> List.sort Int.compare
  in
  let t0 = Unix.gettimeofday () in
  entries
  |> List.iter (fun e ->
      let s = string_of_int e in
      let path = Filename.concat dir s in
      let input = Filename.concat path "input" in
      if Sys.is_directory path && Sys.file_exists input then begin
        let sol = prefix :: Format.sprintf "s%02d" e :: [] in
        try
          for i = 1 to 2 do
            let ic = open_in input in
            try 
              exec (sol @ [string_of_int i]);
              close_in ic;
            with 
            effect GetInput, k -> continue k ic
            | e  -> close_in ic; 
              let bt = Printexc.get_raw_backtrace () in
              Printexc.raise_with_backtrace e bt
          done;
          Ansi.printf "\n";
        with Sys_error msg -> raise (Error msg)
      end
    );
  let t1 = Unix.gettimeofday () in
  let t = 1000. *. (t1 -. t0) in
  let col = if t < 1000. then Ansi.green else if t < 5000. then Ansi.cyan else Ansi.red in
  Ansi.(printf "\n%a%s, total time:   %a%fms%a\n%!" fg yellow  prefix bfg col t clear color)

let run argv =
  match List.tl (Array.to_list argv) with
    [ "list" ] -> list () |> List.iter (fun l -> String.concat " " l |> print_endline)
  |  "all" :: prefix :: dir::[] -> exec_dir prefix dir
  | [ sol ] -> exec [default_prefix; sol; "1"]
  | [ sol; ("1"|"2" as v) ] -> exec [default_prefix; sol; v]
  | [ sol; ("1"|"2" as v); var ] -> exec [default_prefix; sol; v; var]
  | [ prefix; sol ] -> exec [prefix; sol; "1"]
  | [ prefix; sol; ("1"|"2" as v) ] -> exec [prefix; sol; v]
  | [ prefix; sol; ("1"|"2" as v); var ] -> exec [prefix; sol; v; var]
  | l -> raise (Error String.(concat " " ("Invalid argument:" :: l)))


