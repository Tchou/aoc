open CamlinternalFormatBasics
open Format

let bad c = invalid_arg ("scanf: bad conversion \"%" ^ c ^ "\"")

(* See Format.make_printf (non exposed). The general idea is that
   collect takes a format 'fmt' (the GADT below format6), a continuation
   and build the Arg list as it traverses the format. All branches
   have the form
    (fun x -> collect r (fun l -> k (x::l)))
   where the type of x is the current element of the format (e.g. char for %c)
   and r is remaining format.
   We need to duplicate this branch everywhere since in each branch
   the pattern-matching introduces new type equalities.
   Some formats are only present for Format/Printf like functions,
   The impossible cases are blocked by the scanf parser which rejects
   them. We use 'bad' but this should never occur.
*)
let rec collect : type a b c d e f.
  (a, b, c, d, e, f) fmt -> ((a, f) Args.t -> f) -> a =
  fun fmt k ->
  match fmt with
  | End_of_format -> k []
  | Char r  -> (fun x -> collect r (fun l -> k (x :: l)))
  | Caml_char r -> (fun x -> collect r (fun l -> k (x :: l)))

  | String (No_padding, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | String (Lit_padding _ , r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | String _ -> bad "*"

  | Caml_string (No_padding, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Caml_string (Lit_padding _ , r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Caml_string _ -> bad "*"

  | Int (_, No_padding, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int (_, No_padding, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int (_, Lit_padding _, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int (_, Lit_padding _, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int _ -> bad "*"

  | Int32 (_, No_padding, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int32 (_, No_padding, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int32 (_, Lit_padding _, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int32 (_, Lit_padding _, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int32 _ -> bad "*"

  | Nativeint (_, No_padding, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Nativeint (_, No_padding, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Nativeint (_, Lit_padding _, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Nativeint (_, Lit_padding _, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Nativeint _ -> bad "*"

  | Int64 (_, No_padding, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int64 (_, No_padding, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int64 (_, Lit_padding _, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int64 (_, Lit_padding _, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Int64 _ -> bad "*"

  | Float (_, No_padding, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Float (_, No_padding, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Float (_, Lit_padding _, No_precision, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Float (_, Lit_padding _, Lit_precision _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Float _ -> bad "*"

  | Bool (No_padding, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Bool (Lit_padding _, r) -> (fun x -> collect r (fun l -> k (x :: l)))
  | Bool _ -> bad "*"

  | Flush r -> collect r k

  | String_literal (_, r) -> collect r k

  | Char_literal (_, r) -> collect r k

  | Format_arg (_, _, r) -> (fun x -> collect r (fun l -> k (x :: l)))

  | Format_subst _ -> bad "("

  | Alpha _ -> bad "a"  (* %a is invalid in scanf *)

  | Theta _ -> bad "t"  (* %t is invalid in scanf *)

  | Formatting_lit (_, r) -> collect r k

  | Formatting_gen ((Open_tag (Format (f1, _)) | Open_box (Format (f1, _))), r) ->
    collect f1 (fun l1 -> collect r (fun l2 -> k Args.(l1 @ l2)))

  | Reader r -> (fun x -> collect r (fun l -> k (x :: l)))

  | Scan_char_set (_, _, r) -> (fun x -> collect r (fun l -> k (x :: l)))

  | Scan_get_counter (_, r) -> (fun x -> collect r (fun l -> k (x :: l)))

  | Scan_next_char r -> (fun x -> collect r (fun l -> k (x :: l)))

  | Custom _ -> bad "?"

  | Ignored_param (Ignored_int _, r) -> collect r k

  | Ignored_param (ign, r) -> (
      match ign with
      | Ignored_format_subst (_, ty) -> bad "_("
      | Ignored_reader -> collect r k
      | Ignored_char -> collect r k
      | Ignored_caml_char -> collect r k
      | Ignored_string _ -> collect r k
      | Ignored_caml_string _ -> collect r k
      | Ignored_int _ -> collect r k
      | Ignored_int32 _ -> collect r k
      | Ignored_nativeint _ -> collect r k
      | Ignored_int64 _ -> collect r k
      | Ignored_float _ -> collect r k
      | Ignored_bool _ -> collect r k
      | Ignored_format_arg _ -> collect r k
      | Ignored_scan_char_set _ -> collect r k
      | Ignored_scan_get_counter _ -> collect r k
      | Ignored_scan_next_char -> collect r k)

let ls s fmt k =
  let open CamlinternalFormatBasics in
  let Format(f, _) = fmt in
  Scanf.sscanf s fmt (collect f k)
