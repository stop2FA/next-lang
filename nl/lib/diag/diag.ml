type severity = Codes.severity = Error | Warning | Note
type applicability = Machine | Maybe | Hint
type cls = Local | Structural | Cross_file

type edit =
  | Replace of { file : string; path : int list; replace : string }
  | Insert_after of { file : string; path : int list; insert_after : string }
  | Delete of { file : string; path : int list }

type fix = { title : string; applicability : applicability; kind : string option; cls : cls; edits : edit list }
(** [kind]: the 06 §10 fix kind of a refinement fix ([strengthen_precondition], ...); [None] elsewhere. *)

type span_info = {
  span : Loc.span;
  path : int list;
  stage : [ `Source | `Expanded ];
  origin : (string * int list) option;
}

type t = {
  code : string;
  severity : severity;
  message : string;
  explanation : string;
  primary : span_info;
  secondary : (span_info * string) list;
  expected : string option;
  actual : string option;
  env : (string * string * Loc.span option * string option * string option) list;
      (* name, type, span, refinement, source (06 §10: declared | inferred | callee: <name>) *)
  missing : string list;
  fixes : fix list;
  see : string list;
  root_cause_id : string;
  edit_origins : (int list * (string * int list)) list;
      (* fix-edit paths that lie in macro output -> (macro, call path), as for spans (10 §1) *)
  obligation : Yojson.Safe.t option;  (* refinement failures (06 §10): {origin, hypotheses, goal, solver, verdict, rlimit} *)
  counterexample : Yojson.Safe.t option;  (* {model, may_be_spurious} *)
  unsafe_sites : (span_info * string * string) list;
      (* send/*: each capture or value that is not sendable: span, type, reason (07, 10 §1) *)
}

let root_cause_id ~code ~path =
  let h = Digest.to_hex (Digest.string (code ^ "|" ^ String.concat "," (List.map string_of_int path))) in
  String.sub h 0 6

let info span path = { span; path; stage = `Source; origin = None }

let normalise_message m =
  let m = if String.length m > 0 && m.[String.length m - 1] = '.' then String.sub m 0 (String.length m - 1) else m in
  if String.length m > 160 then (
    (* at most 160 bytes with the 3-byte ellipsis (10 §1): cut at 157, backing off to a scalar
       boundary so the UTF-8 stays valid *)
    let k = ref 157 in
    while !k > 0 && Char.code m.[!k] land 0xC0 = 0x80 do decr k done;
    String.sub m 0 !k ^ "\xe2\x80\xa6")
  else m

(* Related codes listed when the caller gives none (10 §6). *)
let default_see = [ ("type/mismatch", [ "type/ambiguous" ]) ]

let make ~code ~span ~path ?(secondary = []) ?(fixes = []) ?expected ?actual ?(missing = []) ?(env = [])
    ?(see = []) ?obligation ?counterexample ?(unsafe_sites = []) message =
  let see = if see = [] then Option.value (List.assoc_opt code default_see) ~default:[] else see in
  let _, severity, explanation = Codes.lookup code in
  let message = normalise_message message in
  {
    code; severity; message; explanation;
    primary = info span path;
    secondary = List.map (fun (s, p, l) -> (info s p, l)) secondary;
    expected; actual; env; missing; fixes; see;
    root_cause_id = root_cause_id ~code ~path;
    edit_origins = [];
    obligation; counterexample;
    unsafe_sites = List.map (fun (s, p, ty, r) -> (info s p, ty, r)) unsafe_sites;
  }

let edit_path = function Replace { path; _ } | Insert_after { path; _ } | Delete { path; _ } -> path

(* Mark the spans and fix edits whose path lies in macro output ([site p] = (macro, call path))
   as expanded-tree coordinates (10 §1). *)
let locate (site : int list -> (string * int list) option) d =
  let si (x : span_info) =
    match (x.stage, site x.path) with `Source, Some o -> { x with stage = `Expanded; origin = Some o } | _ -> x
  in
  let edits = List.concat_map (fun f -> List.map edit_path f.edits) d.fixes in
  {
    d with
    primary = si d.primary;
    secondary = List.map (fun (x, l) -> (si x, l)) d.secondary;
    unsafe_sites = List.map (fun (x, ty, r) -> (si x, ty, r)) d.unsafe_sites;
    edit_origins = List.sort_uniq compare (List.filter_map (fun p -> Option.map (fun o -> (p, o)) (site p)) edits);
  }

let code d = d.code
let phase d = Codes.phase_of_code d.code
let is_error d = d.severity = Error

let severity_str = function Error -> "error" | Warning -> "warning" | Note -> "note"
let path_json p = `List (List.map (fun i -> `Int i) p)

let stage_json stage origin =
  (match stage with `Expanded -> [ ("stage", `String "expanded") ] | `Source -> [])
  @
  match origin with
  | Some (m, cp) -> [ ("origin", `Assoc [ ("macro", `String m); ("call_path", path_json cp) ]) ]
  | None -> []

let span_json ?(with_path = true) (si : span_info) : Yojson.Safe.t =
  let s = si.span in
  let base =
    [ ("file", `String s.file); ("start", `Int s.start.off); ("end", `Int s.stop.off);
      ("line", `Int s.start.line); ("col", `Int s.start.col);
      ("end_line", `Int s.stop.line); ("end_col", `Int s.stop.col) ] @ if with_path then [ ("path", path_json si.path) ] else []
  in
  `Assoc (base @ stage_json si.stage si.origin)

let edit_json ?(origins = []) e =
  let fields =
    match e with
    | Replace { file; path; replace } -> [ ("file", `String file); ("path", path_json path); ("replace", `String replace) ]
    | Insert_after { file; path; insert_after } ->
        [ ("file", `String file); ("path", path_json path); ("insert_after", `String insert_after) ]
    | Delete { file; path } -> [ ("file", `String file); ("path", path_json path); ("delete", `Bool true) ]
  in
  match List.assoc_opt (edit_path e) origins with
  | Some o -> `Assoc (fields @ stage_json `Expanded (Some o))
  | None -> `Assoc fields

let fix_json ?origins f =
  `Assoc
    ((match f.kind with Some k -> [ ("kind", `String k) ] | None -> [])
    @ [ ("title", `String f.title);
      ("applicability", `String (match f.applicability with Machine -> "machine-applicable" | Maybe -> "maybe" | Hint -> "hint"));
      ("class", `String (match f.cls with Local -> "local" | Structural -> "structural" | Cross_file -> "cross-file"));
      ("edits", `List (List.map (edit_json ?origins) f.edits)) ])

let cmp_span (a : Loc.span) (b : Loc.span) =
  match compare a.file b.file with 0 -> compare a.start.off b.start.off | c -> c

let to_json ?(terse = false) d : Yojson.Safe.t =
  let opt k = function Some v -> [ (k, `String v) ] | None -> [] in
  let secondary =
    if d.secondary = [] then []
    else
      let l = List.stable_sort (fun ((a : span_info), _) ((b : span_info), _) -> cmp_span a.span b.span) d.secondary in
      [ ("secondary", `List (List.map (fun (si, l) -> `Assoc [ ("span", span_json si); ("label", `String l) ]) l)) ]
  in
  let env =
    if d.env = [] then []
    else
      [ ( "env",
          `List
            (List.map
               (fun (n, ty, sp, refinement, source) ->
                 `Assoc
                   ([ ("name", `String n); ("type", `String ty) ]
                   @ (match sp with Some s -> [ ("span", span_json ~with_path:false (info s [])) ] | None -> [])
                   @ opt "refinement" refinement @ opt "source" source))
               (List.filteri (fun i _ -> i < 8) d.env)) ) ]
  in
  let unsafe_sites =
    if d.unsafe_sites = [] then []
    else
      [ ( "unsafe_sites",
          `List (List.map (fun (si, ty, r) -> `Assoc [ ("span", span_json si); ("type", `String ty); ("reason", `String r) ]) d.unsafe_sites) ) ]
  in
  let missing = if d.missing = [] then [] else [ ("missing", `List (List.map (fun s -> `String s) d.missing)) ] in
  `Assoc
    ([ ("schema", `Int 1); ("code", `String d.code); ("severity", `String (severity_str d.severity));
       ("message", `String d.message) ]
    @ (if terse then [] else [ ("explanation", `String d.explanation) ])
    @ [ ("span", span_json d.primary) ]
    @ secondary @ opt "expected" d.expected @ opt "actual" d.actual @ env
    @ (match d.obligation with Some o -> [ ("obligation", o) ] | None -> [])
    @ (match d.counterexample with Some c -> [ ("counterexample", c) ] | None -> [])
    @ unsafe_sites @ missing
    @ [ ("fixes", `List (List.map (fix_json ~origins:d.edit_origins) d.fixes));
        ("related", `Assoc [ ("doc", `String ("nl-docs#" ^ d.code)); ("see", `List (List.map (fun s -> `String s) d.see)) ]);
        ("root_cause_id", `String d.root_cause_id) ])

let to_text d =
  let s = d.primary.span in
  let head = Printf.sprintf "%s:%d:%d %s %s: %s" s.file s.start.line s.start.col (severity_str d.severity) d.code d.message in
  String.concat "\n" (head :: List.map (fun f -> "  fix: " ^ f.title) d.fixes)

let sort l =
  let key d = (Codes.phase_rank d.code, d.primary.span.file, d.primary.span.start.off, d.code) in
  List.stable_sort (fun a b -> compare (key a) (key b)) l

let truncate ~max l =
  let rec go n acc = function
    | x :: r when n < max -> go (n + 1) (x :: acc) r
    | rest -> (List.rev acc, List.length rest)
  in
  go 0 [] l

(* The trust surface of a run (06 §8, 10 §2): what was admitted without proof, summed over the
   files. [nli_refined] counts the distinct refined .nli items a file uses; [unsafe_sendable] the
   unsafe_sendable sites and [audited] the sendable (audit ..) items of the imported .nli files
   (07 §9, Send.trust); [paid] the (paid n) items of the imported .nli files;
   [nli_catch] the items of the imported .nli files carrying any (catch ..) kind. *)
type trust = {
  assumed : int; nli_refined : int; partial : int; unsafe_sendable : int; audited : int; lint_allowed : int; provenance : int; paid : int;
  nli_catch : int;
  sql_unchecked : int;  (* the (sql-unchecked ..) vals and the imported policies' global-read and link clauses *)
  sql_skipped : int;  (* the policy-covered query literals left unchecked by --no-refine (no solver run) *)
  sql_hand : int;  (* the hand-written policy-covered query literals the text checker proved *)
  sql_built_unproved : int;  (* the built query literals left without the second check (--no-refine) *)
}

let no_trust =
  { assumed = 0; nli_refined = 0; partial = 0; unsafe_sendable = 0; audited = 0; lint_allowed = 0; provenance = 0; paid = 0; nli_catch = 0; sql_unchecked = 0; sql_skipped = 0; sql_hand = 0; sql_built_unproved = 0 }

let add_trust a b =
  { assumed = a.assumed + b.assumed; nli_refined = a.nli_refined + b.nli_refined; partial = a.partial + b.partial;
    unsafe_sendable = a.unsafe_sendable + b.unsafe_sendable; audited = a.audited + b.audited;
    lint_allowed = a.lint_allowed + b.lint_allowed; provenance = a.provenance + b.provenance; paid = a.paid + b.paid;
    nli_catch = a.nli_catch + b.nli_catch; sql_unchecked = a.sql_unchecked + b.sql_unchecked; sql_skipped = a.sql_skipped + b.sql_skipped;
    sql_hand = a.sql_hand + b.sql_hand; sql_built_unproved = a.sql_built_unproved + b.sql_built_unproved }

let trust_json t : Yojson.Safe.t =
  `Assoc
    ([ ("assumed", `Int t.assumed); ("nli_refined", `Int t.nli_refined); ("partial", `Int t.partial);
      ("unsafe_sendable", `Int t.unsafe_sendable); ("audited", `Int t.audited);
      ("lint_allowed", `Int t.lint_allowed); ("provenance", `Int t.provenance) ]
    (* The paid count is written only when it is non-zero, so a program without paid items has no paid field. *)
    @ (if t.paid > 0 then [ ("paid", `Int t.paid) ] else [])
    (* The nli_catch count follows paid and is likewise written only when non-zero. *)
    @ (if t.nli_catch > 0 then [ ("nli_catch", `Int t.nli_catch) ] else [])
    (* The sql_unchecked count follows nli_catch and is likewise written only when non-zero. *)
    @ (if t.sql_unchecked > 0 then [ ("sql_unchecked", `Int t.sql_unchecked) ] else [])
    (* sql_hand right after sql_unchecked, then sql_built_unproved, then sql_skipped *)
    @ (if t.sql_hand > 0 then [ ("sql_hand", `Int t.sql_hand) ] else [])
    @ (if t.sql_built_unproved > 0 then [ ("sql_built_unproved", `Int t.sql_built_unproved) ] else [])
    @ if t.sql_skipped > 0 then [ ("sql_skipped", `Int t.sql_skipped) ] else [])

(* The text summary's trust part: the non-zero counts, " (trust: 1 assumed, 2 partial)"; "" when all are 0. *)
let trust_text t =
  let parts =
    List.filter_map
      (fun (n, label) -> if n > 0 then Some (Printf.sprintf "%d %s" n label) else None)
      [ (t.assumed, "assumed"); (t.nli_refined, "nli_refined"); (t.partial, "partial");
        (t.unsafe_sendable, "unsafe_sendable"); (t.audited, "audited"); (t.provenance, "provenance"); (t.paid, "paid");
        (t.nli_catch, "nli_catch"); (t.sql_unchecked, "sql_unchecked"); (t.sql_hand, "sql_hand");
        (t.sql_built_unproved, "sql_built_unproved"); (t.sql_skipped, "sql_skipped") ]
  in
  if parts = [] then "" else " (trust: " ^ String.concat ", " parts ^ ")"

let summary_json ~errors ~warnings ~suppressed ?(trust = no_trust) ?(contracts = (0, 0, 0)) ~truncated ?elapsed_ms ~ok () : Yojson.Safe.t =
  `Assoc
    [ ( "summary",
        `Assoc
          ([ ("errors", `Int errors); ("warnings", `Int warnings); ("suppressed", `Int suppressed); ("trust", trust_json trust);
             ( "contracts",
               let fns, contracted, refined_types = contracts in
               `Assoc [ ("fns", `Int fns); ("contracted", `Int contracted); ("refined_types", `Int refined_types) ] );
             ("truncated", `Bool truncated) ]
          @ (match elapsed_ms with Some t -> [ ("elapsed_ms", `Int t) ] | None -> [])
          @ [ ("ok", `Bool ok) ]) ) ]
