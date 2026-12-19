(* nl names to OCaml names (11 §5). Pure string functions plus the per-scope collision check. *)

let reserved =
  [ "and"; "as"; "assert"; "asr"; "begin"; "class"; "constraint"; "do"; "done"; "downto"; "else"; "end";
    "exception"; "external"; "false"; "for"; "fun"; "function"; "functor"; "if"; "in"; "include"; "inherit";
    "initializer"; "land"; "lazy"; "let"; "lor"; "lsl"; "lsr"; "lxor"; "match"; "method"; "mod"; "module";
    "mutable"; "new"; "nonrec"; "object"; "of"; "open"; "or"; "private"; "rec"; "sig"; "struct"; "then"; "to";
    "true"; "try"; "type"; "val"; "virtual"; "when"; "while"; "with"; "effect" ]

let dashes s = String.map (fun c -> if c = '-' then '_' else c) s
let last_char s = if s = "" then None else Some s.[String.length s - 1]
let drop_last s = String.sub s 0 (String.length s - 1)

(* A marked local [name__n] keeps its suffix: the mapping applies to [name] only. *)
let split_mark s =
  match String.rindex_opt s '_' with
  | Some i when i > 1 && s.[i - 1] = '_' && i + 1 < String.length s
                && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub s (i + 1) (String.length s - i - 1)) ->
      (String.sub s 0 (i - 1), String.sub s (i - 1) (String.length s - i + 1))
  | _ -> (s, "")

let value s =
  (* a compiler eta parameter's [$] marker (Tast.eta_param) is not part of its OCaml name *)
  let s = if String.ends_with ~suffix:"$" s then String.sub s 0 (String.length s - 1) else s in
  let base, mark = split_mark s in
  let v =
    match last_char base with
    | Some '?' -> "is_" ^ dashes (drop_last base)
    | Some '!' -> dashes (drop_last base)
    | _ -> dashes base
  in
  let v = if v <> "" && v.[0] >= 'A' && v.[0] <= 'Z' then String.uncapitalize_ascii v else v in
  (if List.mem v reserved then v ^ "_" else v) ^ mark

let ctor s = String.capitalize_ascii (dashes s)
let modname s = String.capitalize_ascii (dashes s)
(* 11 §5: a file name that starts with a digit gets the prefix N (0001-length.nl is N0001_length). *)
let file_module path =
  let m = modname (Filename.remove_extension (Filename.basename path)) in
  if m <> "" && m.[0] >= '0' && m.[0] <= '9' then "N" ^ m else m

(* OCaml modules the emitted code references by name: a user module spelled like one of them gets
   a trailing underscore, so emitted prelude calls keep their meaning (11 §8 gotcha 4). *)
let emitted_modules =
  [ "List"; "String"; "Result"; "Option"; "Stdlib"; "Nl_rt"; "Eio_main"; "Eio"; "Eio_unix"; "Array"; "Int"; "Float";
    "Char"; "Seq"; "Printf"; "Atomic"; "Format"; "Buffer"; "Hashtbl"; "Bool"; "Printexc";
    (* the typed catch row arms name Unix.Unix_error, Unix.error_message and Yojson.* *)
    "Unix"; "Yojson";
    (* the re library, which a program using the Regex prelude links *)
    "Re" ]

let user_module s =
  let m = modname s in
  if List.mem m emitted_modules then m ^ "_" else m

(* OCaml module names the runtime library owns and emitted code names but [user_module]
   does not rename: [Nl_rt] and every [Nl_rt_*] (nl_rt.mssql, nl_rt.sql, nl_rt.tds, nl_rt.https .. are
   (wrapped false); module mode inlines [Nl_rt] and [Nl_rt_eio]), and the library heads of prelude shims and
   derivers ([Sexplib0], [QCheck2]). A user module emitted under one of them would take the library's place
   for every reference below it (the [Nl_rt_mssql.exec] in a query runner a (sql-queries ..) form builds
   would call the user's [exec]), so it is refused, not renamed; [Nl-rt] itself, renamed [Nl_rt_], is
   refused by the same rule. *)
let runtime_owned_modules = [ "Sexplib0"; "QCheck2" ]

let runtime_owned ml = ml = "Nl_rt" || String.starts_with ~prefix:"Nl_rt_" ml || List.mem ml runtime_owned_modules

(* Names of one scope whose trailing '!' is dropped onto another name of the scope: they are
   spelled [<name>_mut] instead (11 §5: push, push! -> push, push_mut). *)
let mut_names (names : string list) =
  List.filter
    (fun n -> last_char n = Some '!' && List.exists (fun m -> m <> n && last_char m <> Some '!' && value m = value n) names)
    names

let scoped_value ~muts n = if List.mem n muts then value n ^ "_mut" else value n

(* A user value spelled like an unqualified OCaml name that emitted prelude calls use ([shadow]),
   gets a trailing underscore; [muts] are the names spelled [_mut] ([mut_names]). *)
let user_value ?(muts = []) ~shadow s =
  let v = scoped_value ~muts s in
  if List.mem v shadow then v ^ "_" else v

(* One scope's definitions [(nl name, span, path)] in definition order: the second nl name that maps
   to an OCaml name already taken by a different nl name is reported, with the first as secondary.
   [dups]: the namespace forbids redefinition in OCaml (modules, module types), so a repeated nl
   name is reported too, and names are spelled as modules. [shadow]: for a value scope, the names
   [user_value] renames, so ref (spelled ref_) collides with a ref_ of the same scope.
   [spell] (default [modname], with [dups] only) is how the namespace prints a name: modules pass
   [user_module], so Int and Int_ (both emitted Int_) collide. *)
let check_collisions ?(dups = false) ?(shadow = []) ?(spell = modname) (defs : (string * Loc.span * int list) list) : Diag.t list =
  let seen = Hashtbl.create 16 in
  let muts = mut_names (List.map (fun (n, _, _) -> n) defs) in
  List.filter_map
    (fun (n, span, path) ->
      let ml = if dups then spell n else user_value ~muts ~shadow n in
      match Hashtbl.find_opt seen ml with
      | Some (n0, span0, path0) when n0 <> n || dups ->
          Some
            (Diag.make ~code:"emit/name-collision" ~span ~path
               ~secondary:[ (span0, path0, Printf.sprintf "%s is defined here and also maps to %s" n0 ml) ]
               ~fixes:
                 [ { Diag.title = Printf.sprintf "rename %s or %s" n n0; applicability = Maybe; kind = None; cls = Local; edits = [] } ]
               (if n0 = n then Printf.sprintf "%s is defined twice in this scope; OCaml forbids redefining it" n
                else Printf.sprintf "%s and %s both map to the OCaml name %s" n0 n ml))
      | Some _ -> None
      | None ->
          Hashtbl.replace seen ml (n, span, path);
          None)
    defs
