(* The Ui name pass. Reads [Tast]; never rewrites it. See ui_check.mli. *)

open Tast

(* ---------- the lists (ui_lists.sexp, embedded as Ui_lists_data.src) ---------- *)

type sx = A of string | L of sx list

(* atoms, "strings" without escapes, parens, line comments after a semicolon: the whole grammar of ui_lists.sexp *)
let parse_lists src =
  let n = String.length src in
  let i = ref 0 in
  let rec items acc =
    if !i >= n then List.rev acc
    else
      match src.[!i] with
      | ' ' | '\n' | '\t' | '\r' -> incr i; items acc
      | ';' -> while !i < n && src.[!i] <> '\n' do incr i done; items acc
      | '(' -> incr i; let l = items [] in items (L l :: acc)
      | ')' -> incr i; List.rev acc
      | '"' ->
          let j = String.index_from src (!i + 1) '"' in
          let s = String.sub src (!i + 1) (j - !i - 1) in
          i := j + 1;
          items (A s :: acc)
      | _ ->
          let j = ref !i in
          while !j < n && not (String.contains " \n\t\r()\";" src.[!j]) do incr j done;
          let s = String.sub src !i (!j - !i) in
          i := !j;
          items (A s :: acc)
  in
  items []

let lists = lazy (parse_lists Ui_lists_data.src)

let section name =
  match List.find_map (function L (A h :: rest) when h = name -> Some rest | _ -> None) (Lazy.force lists) with
  | Some r -> r
  | None -> invalid_arg ("ui_lists.sexp: no section " ^ name)

let atoms name = List.map (function A s -> s | L _ -> invalid_arg ("ui_lists.sexp: " ^ name)) (section name)
let tags = atoms "tags"
let attributes = atoms "attributes"
let prefixes = atoms "attribute-prefixes"
let refused = List.map (function L [ A n; A r ] -> (n, r) | _ -> invalid_arg "ui_lists.sexp: refused") (section "refused")

(* ---------- the pass ---------- *)

let el_ml = "Nl_rt.Ui.el"
let attr_ml = "Nl_rt.Ui.attr"
let data_ml = "Nl_rt.Ui.data"

let prelude_ml (e : expr) = match e.e with Var { nli = Some { origin = `Prelude; ml_name; _ }; _ } -> Some ml_name | _ -> None

exception Found

let mentions (f : file) =
  try
    List.iter
      (Infer.iter_expr (fun e -> match prelude_ml e with Some ml when String.starts_with ~prefix:"Nl_rt.Ui." ml -> raise Found | _ -> ()))
      (Ui_roots.bodies f);
    false
  with Found -> true

let clip n s =
  if String.length s <= n then s
  else
    let k = ref (max 0 (n - 3)) in
    while !k > 0 && Char.code s.[!k] land 0xC0 = 0x80 do decr k done;
    String.sub s 0 !k ^ "\xe2\x80\xa6"

(* [a-z][a-z0-9-]* *)
let plain_name s =
  s <> ""
  && (match s.[0] with 'a' .. 'z' -> true | _ -> false)
  && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) s

let tag_msg = function
  | None -> "the tag must be a string literal: `Ui.el` checks it against the element list"
  | Some t ->
      Printf.sprintf "`%s` is not an allowed element: script iframe object embed base link meta are excluded; others need a sibling `.ml`" (clip 40 t)

let attr_reason n =
  match List.assoc_opt n refused with
  | Some r -> r
  | None ->
      if String.starts_with ~prefix:"on" n then "event handlers are `Ui.on-\xe2\x80\xa6` attributes"
      else "it is not in the attribute list; an attribute outside it needs a sibling `.ml`"

(* A prefix needs at least one character after it ([aria-] alone is no attribute; 03 §4.11). *)
let attr_ok n =
  List.mem n attributes
  || List.exists (fun p -> String.length n > String.length p && String.starts_with ~prefix:p n && plain_name n) prefixes

let check_name ml (arg : expr option) =
  let lit = match arg with Some { e = Lit (Ast.LString s); _ } -> Some s | _ -> None in
  if ml = el_ml then match lit with Some t when List.mem t tags -> None | _ -> Some ("ui/tag-name", tag_msg lit)
  else if ml = attr_ml then
    match lit with
    | None -> Some ("ui/attr-name", "the attribute name must be a string literal: `Ui.attr` checks it against the attribute list")
    | Some n when attr_ok n -> None
    | Some n when List.mem n prefixes -> Some ("ui/attr-name", Printf.sprintf "`%s` needs a name after the prefix, e.g. `aria-label`" n)
    | Some n -> Some ("ui/attr-name", Printf.sprintf "`%s` is not a plain attribute: %s" (clip 40 n) (attr_reason n))
  else
    match lit with
    | None -> Some ("ui/attr-name", "the data attribute name must be a string literal: `Ui.data` checks its characters")
    | Some n when plain_name n -> None
    | Some n -> Some ("ui/attr-name", Printf.sprintf "`%s` is not a data attribute name: lowercase letters, digits and `-`" (clip 40 n))

let checked ml = ml = el_ml || ml = attr_ml || ml = data_ml

let check_file (f : file) : Diag.t list =
  let acc = ref [] in
  let heads = ref [] in
  let report (at : expr) = function
    | Some (code, msg) -> acc := Diag.make ~code ~span:at.loc ~path:at.path msg :: !acc
    | None -> ()
  in
  let visit (e : expr) =
    match e.e with
    | App (h, (a :: _ as _args)) -> (
        match prelude_ml h with
        | Some ml when checked ml ->
            heads := h :: !heads;
            report a (check_name ml (Some a))
        | _ -> ())
    | Var _ -> (
        match prelude_ml e with
        | Some ml when checked ml && not (List.memq e !heads) -> report e (check_name ml None)
        | _ -> ())
    | _ -> ()
  in
  (* iter_expr visits an App before its head, so the head is recorded before it is seen *)
  List.iter (Infer.iter_expr visit) (Ui_roots.bodies f);
  Diag.sort (List.rev !acc)
