type t = { re : Re.t; c : Re.re }
type m = Re.Group.t
type flag = Caseless | Multiline | Dotall | Ungreedy
type piece = Text of string | Delim of m

(* compiled eagerly: a Lazy.t forced from two domains raises *)
let make re = { re; c = Re.compile re }

let opt_of_flag = function Caseless -> `Caseless | Multiline -> `Multiline | Dotall -> `Dotall | Ungreedy -> `Ungreedy

let of_text_with flags s =
  match Re.Perl.re_result ~opts:(List.map opt_of_flag flags) s with
  | Ok re -> make re
  | Error _ -> Nl_rt.abort ("Regex.of-text: pattern refused at run time: " ^ s)

let of_text s = of_text_with [] s
let lit s = make (Re.str s)
let seq ts = make (Re.seq (List.map (fun t -> t.re) ts))
let alt ts = make (Re.alt (List.map (fun t -> t.re) ts))
let anything = make (Re.rep Re.any)
let group t = make (Re.group t.re)
let matches r s = Re.execp r.c s
let find_opt r s = Re.exec_opt r.c s
let find_all r s = Re.all r.c s

let matched g =
  match Re.Group.get_opt g 0 with Some s -> s | None -> Nl_rt.abort "Regex.matched: group 0 missing"

(* bounded here: re's own bound check overflows for max_int (re 1.14's Mark_infos) *)
let group_opt g i = if i < 0 || i >= Re.Group.nb_groups g then None else Re.Group.get_opt g i

let span g =
  match Re.Group.offset_opt g 0 with Some p -> p | None -> Nl_rt.abort "Regex.span: group 0 missing"

let replace r f s = Re.replace ~all:true r.c ~f s
let replace_first r f s = Re.replace ~all:false r.c ~f s
let replace_text r by s = Re.replace_string ~all:true r.c ~by s
let split r s = Re.split r.c s
let split_full r s = List.map (function `Text x -> Text x | `Delim g -> Delim g) (Re.split_full r.c s)
