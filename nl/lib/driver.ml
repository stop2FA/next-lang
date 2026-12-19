type format = Json | Text

type opts = {
  format : format;
  max_diagnostics : int;
  terse : bool;
  deterministic : bool;
  deny_warnings : bool;
  strict : bool;
  fmt_check : bool;
  runtime_checks : bool;  (* instrument the emitted code (06 §8); off by default, on for nl test *)
  refine : bool;  (* run the refinement checker after Total (06); on by default, off with --no-refine *)
  cache : bool;  (* consult and fill the proof cache (06 §9); off with --no-cache *)
  budget : int option;  (* --budget N: the default rlimit of an obligation without (budget n) *)
  deny_assume : bool;  (* --deny-assume: every (assume p) is refine/assume-denied (06 §5) *)
  deny_unsafe : bool;  (* --deny-unsafe: every unsafe_sendable is send/unsafe-denied (07 §9) *)
  send : bool;  (* run the send pass (07); on by default, no CLI flag *)
  target : Target.t;  (* --target: ocaml (native, the default) or melange *)
}

let default_opts () =
  {
    format = (if Unix.isatty Unix.stdout then Text else Json);
    max_diagnostics = 20;
    terse = false;
    deterministic = false;
    deny_warnings = false;
    strict = false;
    fmt_check = false;
    runtime_checks = false;
    refine = true;
    cache = true;
    budget = None;
    deny_assume = false;
    deny_unsafe = false;
    send = true;
    target = Target.Ocaml;
  }

(* An I/O error names the file (a directory given as a file reads as "Is a directory"). *)
let read_bytes path =
  try Source.read path
  with Sys_error m when not (String.starts_with ~prefix:path m) -> raise (Sys_error (path ^ ": " ^ m))

let end_pos src : Loc.pos =
  let line = ref 1 and col = ref 1 in
  String.iter (fun c -> if c = '\n' then (incr line; col := 1) else incr col) src;
  { off = String.length src; line = !line; col = !col }

let not_canonical path src =
  let span = { Loc.file = path; start = Loc.dummy_pos; stop = end_pos src } in
  Diag.make ~code:"parse/not-canonical" ~span ~path:[ 0 ]
    ~fixes:[ { Diag.title = "run nl fmt"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    "file is not in canonical form"

let blocking opts (d : Diag.t) =
  match d.severity with Diag.Error -> true | Warning -> opts.deny_warnings | Note -> false

(* 11 §5: foo-bar.nl is module Foo_bar; 0001-x.nl is N0001_x *)
let module_name_of path = Mlname.file_module path

(* One file through every phase, in-process: reader -> expander -> core parse -> inference
   (modules, rows, exhaustiveness) -> termination and measures -> refinement (06, unless
   [refine] is false) -> the send pass (07, unless [send] is false; it runs on every file that
   typed, whatever refinement reported). A phase that reports an error stops the pipeline (later phases would only
   cascade, 10 §2). [tast] is [Some] iff no diagnostic is an error. [core] and [macros] are what
   the tools (Tools) read besides the typed tree; [trust] is the file's trust surface (06 §8),
   counted once the file types (zero when an earlier phase stops it). *)
type analysis = {
  tast : Tast.file option;
  core : Ast.top list;
  macros : Macro.t list;
  diags : Diag.t list;
  site : int list -> (string * int list) option;  (* [expansion_site] of this file's expansion *)
  locate : Diag.t -> Diag.t;  (* [locate_at_call] of this file: a later phase's diagnostic at its macro call site (10 §1) *)
  trust : Diag.trust;
  contracts : Contracts.t;  (* contract coverage of the typed file; zero when it did not type *)
  expanded : Sexp.t list;
}

(* A post-expansion path lies in macro output when some expansion happened at a prefix of it
   (a top-level splice at its top): the outermost such expansion, whose call is user-written, is
   (macro, call path) — where the agent edits (10 §1).
   The step paths are indexed once (the first step at each path), so a query looks up p's
   prefixes shortest first: O(depth) lookups, not a pass over every step. *)
let expansion_site (steps : Expand.step list) =
  let at = Hashtbl.create (List.length steps) in
  List.iter (fun (st : Expand.step) -> if not (Hashtbl.mem at st.path) then Hashtbl.add at st.path st.macro) steps;
  fun p ->
    let rec go rev_pre rest =
      let pre = List.rev rev_pre in
      match Hashtbl.find_opt at pre with
      | Some m -> Some (m, pre)
      | None -> ( match rest with x :: rest -> go (x :: rev_pre) rest | [] -> None)
    in
    if Hashtbl.length at = 0 then None else go [] p

(* The solver diagnostics of 06 §9 are about the file as a whole: a zero-width span at its start,
   path []. *)
let file_start file = { Loc.file; start = Loc.dummy_pos; stop = Loc.dummy_pos }

let solver_missing file =
  Diag.make ~code:"refine/solver-missing" ~span:(file_start file) ~path:[]
    ~fixes:[ { Diag.title = "install Z3 4.13.3, or pass --no-refine"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    "z3 was not found on PATH; install Z3 4.13.3 or pass --no-refine"

let solver_version file v =
  Diag.make ~code:"refine/solver-version" ~span:(file_start file) ~path:[]
    ~fixes:[ { Diag.title = "install Z3 " ^ Solver.z3_version; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "z3 %s is not the pinned version %s; verdicts and the proof cache may not reproduce" v Solver.z3_version)

(* The node at a source path (index 0 of a list is its head). *)
let rec subtree (sx : Sexp.t) = function
  | [] -> Some sx
  | i :: rest -> (
      match sx.node with
      | List (_, kids) when i >= 0 && i < List.length kids -> subtree (List.nth kids i) rest
      | _ -> None)

(* 10 §1: a diagnostic spanned inside a macro expansion is reported at the source node of the
   outermost call ([origin] keeps the macro and its call path). A span already inside the call's own
   text (the user's arguments, a deriver's clause) is kept, as is everything not in an expansion; a
   call path with no source node (it should not happen) leaves the span as it was. *)
let call_site_span (tops : Sexp.top list) cp =
  match cp with
  | i :: rest -> Option.bind (List.nth_opt tops i) (fun (t : Sexp.top) -> Option.map (fun (x : Sexp.t) -> x.span) (subtree t.form rest))
  | [] -> None

let locate_at_call ~tops site d =
  let d = Diag.locate site d in
  let at (x : Diag.span_info) =
    match (x.stage, x.origin) with
    | `Expanded, Some (_, cp) -> (
        match call_site_span tops cp with
        | Some c when not (c.file = x.span.file && c.start.off <= x.span.start.off && x.span.stop.off <= c.stop.off) -> { x with span = c }
        | _ -> x)
    | _ -> x
  in
  { d with primary = at d.primary; secondary = List.map (fun (x, l) -> (at x, l)) d.secondary;
    unsafe_sites = List.map (fun (x, ty, r) -> (at x, ty, r)) d.unsafe_sites }

(* The library default of [refine] is off, so the earlier phases' unit tests run without z3; the
   CLI's default ([default_opts]) is on. *)
let analyse ?(strict = false) ?(refine = false) ?(cache = true) ?budget ?(deny_assume = false) ?(deny_unsafe = false) ?(send = true) ?(target = Target.Ocaml) ~file src : analysis =
  Target.current := target;
  let r = Reader.read_string ~file src in
  let module_name = module_name_of file in
  let ex = Expand.expand_program ~file ~known_globals:[] ~module_name r.tops in
  let early = r.diags @ ex.diags in
  (* a deriver with no melange runtime, at its clause; kept out of [early] so that it
     does not stop the pipeline and hide the file's other diagnostics *)
  let derived = Target_check.derivers ~target ~span_of:(call_site_span r.tops) ex.steps in
  let site = expansion_site ex.steps in
  let locate = locate_at_call ~tops:r.tops site in
  let stop ?(core = []) ?(expanded = []) ds =
    { tast = None; core; macros = ex.macros; diags = Diag.sort ds; site; locate; trust = Diag.no_trust; contracts = Contracts.zero; expanded }
  in
  if List.exists Diag.is_error early then stop early
  else
    (* 10 §1: later phases report source paths, so each expanded top is pathed from the source top
       it came from (a spliced form from its splice call). [nl expand] keeps its own numbering. *)
    let src_tops =
      List.map2
        (fun ((tp : Sexp.top), (src : Sexp.t)) i ->
          (* a form that kept its top-level source path (also a module whose members were derived)
             and a derived form (pathed under its derive clause) keep their source paths; a
             spliced form is pathed from its splice call *)
          let derived = match src.origin with Some (m, _) -> String.starts_with ~prefix:"derive/" m || m = "sql-queries" | None -> false in
          { tp with form = (if src.path = [ i ] || derived then src else Sexp.repath [ i ] tp.form) })
        (List.combine ex.tops ex.source_forms) ex.sources
    in
    let tops, pd = Core_parse.program src_tops in
    let pd = List.map locate pd in
    (* a staff/principal TYPE with no module path, at the form's (principal ..) clause, before
       its built items fail to type *)
    let pd = if List.exists Diag.is_error early then pd else pd @ Sql_build_premise.before ~file r.tops in
    let early = early @ pd in
    let expanded = List.map (fun (t : Sexp.top) -> t.form) src_tops in
    if List.exists Diag.is_error early then stop ~core:tops ~expanded early
    else
      let call_span = call_site_span r.tops in
      (* each top-level item a (sql-queries ..) form expands to, judged in the scope the
         type checker meets it in; a re-bound name stops the pipeline before its type errors *)
      let gen_items = List.filter_map (fun (tp : Sexp.top) -> match tp.form.origin with Some ("sql-queries", _) -> Some (tp.form.path, tp.form) | _ -> None) src_tops in
      let premises = lazy (Sql_build_premise.forms ~file r.tops) in
      let shadowed = ref [] in
      let hook env (t : Ast.top) =
        match (List.assoc_opt t.path gen_items, t.path) with
        | Some item, i :: _ when i < List.length r.tops ->
            let form = (List.nth r.tops i).form in
            let premise = List.find_map (fun (j, at, tys) -> if j = i then Some (at, tys) else None) (Lazy.force premises) in
            shadowed := !shadowed @ Sql_build_shadow.check ~tops:r.tops ~form_at:(form.span, form.path) ~premise env t item
        | _ -> ()
      in
      let f, td =
        Fun.protect ~finally:(fun () -> Infer_top.gen_hook := fun _ _ -> ()) @@ fun () ->
        Infer_top.gen_hook := hook;
        Modules.infer_file ~strict ~site ~call_span ~marks:ex.marks
          ~macro_defs:
            (List.map (fun (m : Macro.t) -> ((match m.def_module with _ :: r -> r | [] -> []), m)) ex.all_macros)
          ~file ~src ~module_name tops in
      let shadowed = Sql_build_shadow.diags !shadowed in
      if shadowed <> [] then stop ~core:tops ~expanded (early @ List.map locate shadowed) else
      let td = List.map locate td in
      (* a library exposing Domain or Thread, at its (require ..) form; the file
         still types *)
      let forbidden =
        List.filter_map
          (fun (l, (span, path)) -> if Nli.forbidden_library l then Some (locate (Nli.forbidden_import ~span ~path l)) else None)
          f.require_sites
      in
      let typed = not (List.exists Diag.is_error (early @ td)) in
      (* the termination check (04 §2) needs a clean typed tree *)
      let total =
        if not typed then []
        else (
          let acc = ref [] in
          Total.check_file ~src ~report:(fun d -> acc := locate d :: !acc) f;
          !acc)
      in
      let measures =
        if not typed then []
        else
          let names = Ast.measure_names tops in
          let shape = Measure.validate ~measures:names f in
          (* 06 §3 condition 3: each arm is a predicate-grammar term (needs the shape conditions) *)
          List.map locate (if shape <> [] then shape else Lift.validate ~measures:names f)
      in
      (* 06 §5: under --deny-assume every assume is an error, whether or not the checker runs *)
      let denied = if deny_assume && typed then List.map locate (Trust.deny f) else [] in
      (* the refinement checker (06) needs a clean typed tree; one z3 per file, started on first use by Refine or the
         sql-policy phase, stopped once *)
      let shared = ref None and missing = ref false in
      let get_solver () =
        match !shared with
        | Some s -> Some s
        | None when !missing -> None
        | None -> ( match Solver.start () with Ok s -> shared := Some s; Some s | Error `Missing -> missing := true; None)
      in
      Fun.protect ~finally:(fun () -> Option.iter Solver.stop !shared) @@ fun () ->
      let refined =
        if (not refine) || List.exists Diag.is_error (early @ td @ total @ measures) then []
        else
          match get_solver () with
          | None -> [ solver_missing file ]
          | Some s ->
                (fun () ->
                  let v = Solver.version s in
                  let opts = { Refine.rlimit = Option.value budget ~default:Refine.default_opts.rlimit; cache } in
                  (* an undetected version keys nothing the memo can trust *)
                  if v = "unknown" then State.uncacheable := true;
                  (if v <> Solver.z3_version then [ solver_version file v ] else [])
                  @ List.map locate (Refine.check_file ~measures:(Ast.measure_names tops) ~src ~target (Some s) opts f)) ()
      in
      (* the send pass (07): whenever the file typed, after Total and Refine, independent of
         [refine] and of refinement errors *)
      let sent = if send && typed then List.map locate (Send.check_file ~deny_unsafe ~forms:(List.map (fun (tp : Sexp.top) -> tp.form) src_tops) f) else [] in
      (* the Once pass: after send, on files that mention a once type *)
      let onced = if typed && Once.mentions f then List.map locate (Once.check_file ~src:src_tops f) else [] in
      (* the query pass: after Once, on files that mention Sql. *)
      let sqled = if typed && Sql_check.mentions f then List.map locate (Sql_check.check_file f) else [] in
      (* the imported policies' types and the (sql-unchecked ..) vals, on every typed file *)
      let sqled = if typed then sqled @ List.map locate (Sql_check.policy_items f) else sqled in
      (* the sql-policy phase: after the query pass, on files importing a policy, over the
         shared z3; --no-refine decides nothing and counts the covered literals (trust.sql_skipped) *)
      (* [decided] when z3 ran the policy phase; when it did not, the covered literals are counted, the
         hand ones in sql_skipped and the built ones in sql_built_unproved *)
      let policied, decided =
        if not (typed && Sql_policy.mentions f) then ([], false)
        else if not refine then ([], false)
        else
          match get_solver () with
          | None -> ((if List.exists (fun d -> Diag.code d = Diag.code (solver_missing file)) refined then [] else [ solver_missing file ]), false)
          | Some _ ->
              (List.map locate (Sql_policy.check_file ~solver:get_solver ~cache ~rlimit:(Option.value budget ~default:Solver.default_rlimit) f), true)
      in
      (* kind 2, the effect shape, a walk with no solver: decided under --no-refine too *)
      let policied = if typed && Sql_policy.mentions f then policied @ List.map locate (Sql_policy.shape_diags f) else policied in
      (* the route pass: after the query pass, on files that apply Route.make *)
      let routed = if typed && Route_check.mentions f then List.map locate (Route_check.check_file f) else [] in
      (* the regex pass: after the route pass, on files that reference Regex.of-text or of-text-with *)
      let regexed = if typed && Regex_check.mentions f then List.map locate (Regex_check.check_file f) else [] in
      (* the https pass: after the regex pass, on files that reference Https.origin,
         Https.with-header or Https.with-secret-header *)
      let httpsed = if typed && Https_check.mentions f then List.map locate (Https_check.check_file f) else [] in
      (* the ui name pass: after the query pass, on files that mention Ui. *)
      let uied = if typed && Ui_check.mentions f then List.map locate (Ui_check.check_file f) else [] in
      (* the target pass: the other target's prelude items, melange's refused
         modules, and (require ..) libraries of the other target *)
      let targeted = if typed then List.map locate (Target_check.check_file ~target ~site ~core:tops f @ Target_check.requires ~target f) else [] in
      (* a second-check error at a built literal is internal/ice at its (query ..) form; a diagnostic
         of a built query is reported once per query, not once per principal case *)
      (* the mint rule over a form's staff/principal TYPE, at its (principal ..) clause, with or without z3;
         the second check's copies of that refusal at the form's literals are explained, not internal/ice *)
      let premised = if typed then Sql_build_premise.after ~file r.tops f else [] in
      let explained = List.map fst premised in
      (* both passes at once, so a query's second-check refusals are one internal/ice *)
      let sqled = Sql_build_expand.reclassify ~explained r.tops ~expanded (sqled @ policied) and policied = [] in
      let all = Diag.sort @@ Sql_build_expand.once_per_query (early @ td @ forbidden @ total @ measures @ denied @ refined @ sent @ onced @ sqled @ policied @ List.map snd premised @ routed @ regexed @ httpsed @ uied @ targeted @ derived) in
      (* proved hand literals in sql_hand once z3 decided; a built literal never there *)
      let sql_hand, sql_built_unproved, sql_skipped =
        if not (typed && Sql_policy.mentions f) then (0, 0, 0)
        else if decided then (List.length (Trust.sql_hand_proved ~site f all), 0, 0)
        else
          let hand, built = Trust.sql_sites ~site f in
          (0, List.length built, List.length hand)
      in
      { tast = (if List.exists Diag.is_error all then None else Some f); core = tops;
        macros = ex.macros; diags = all; site; locate;
        trust = (if typed then { (Trust.count ~site ~call_span ~core:tops f) with sql_skipped; sql_hand; sql_built_unproved } else Diag.no_trust);
        contracts = (if typed then Contracts.of_file ~site f else Contracts.zero); expanded }

let check_source ?strict ?refine ?cache ?budget ?deny_assume ?deny_unsafe ?send ?target ~file src : Tast.file option * Diag.t list =
  let a = analyse ?strict ?refine ?cache ?budget ?deny_assume ?deny_unsafe ?send ?target ~file src in
  (a.tast, a.diags)

(* the emission options with no melange form, refused at the file start before emitting *)
let melange_refusals ~runtime_checks ~mode ~file =
  let at m = Diag.make ~code:"emit/target-unsupported" ~span:{ Loc.dummy with file } ~path:[] m in
  (if runtime_checks then
     [ at "`--runtime-checks` emits 63-bit range checks, which have no melange form; drop it under `--target melange`" ]
   else [])
  @ match mode with Some (Emit_file.Module _) -> [ at "`--module` has no melange form; emit a project with `--out`" ] | _ -> []

(* [analyse], then emission (11) when the earlier phases are clean: emit-phase diagnostics
   (name collisions, unknown libraries, unsupported constructs, ocamlformat rejections) are part of
   [nl check]. [Ok output] iff the file emits. Emission reads the typed tree only, never the
   checker's results, so the output does not depend on [refine] (06 §8). *)
let check_and_emit ?strict ?runtime_checks ?mode ?refine ?cache ?budget ?deny_assume ?deny_unsafe ?send ?target ~file src : analysis * (Emit_file.output, unit) result =
  let a = analyse ?strict ?refine ?cache ?budget ?deny_assume ?deny_unsafe ?send ?target ~file src in
  let target = Option.value target ~default:Target.Ocaml in
  let refused =
    match target with
    | Target.Melange -> melange_refusals ~runtime_checks:(Option.value runtime_checks ~default:false) ~mode ~file
    | Target.Ocaml -> []
  in
  if refused <> [] then ({ a with tast = None; diags = Diag.sort (a.diags @ refused) }, Error ())
  else
  match a.tast with
  | None -> (a, Error ())
  | Some f -> (
      match
        match Emit_file.module_name_reserved ~target ~file f.module_name with
        | Some d -> Error [ d ]
        | None -> Emit_file.file ~target ?runtime_checks ?mode ~path:file f
      with
      | Ok o ->
          (* 06 §8: a refinement with no executable form is not checked, with a warning *)
          let skipped = if Option.value runtime_checks ~default:false then List.map a.locate (Instrument.skipped (Erase.file ~runtime_checks:true f)) else [] in
          (* module mode's emit/runtime-used *)
          let warnings = List.map (Diag.locate a.site) o.warnings in
          ({ a with diags = Diag.sort (a.diags @ skipped @ warnings) }, Ok o)
      | Error ds -> ({ a with tast = None; diags = Diag.sort (a.diags @ List.map (Diag.locate a.site) ds) }, Error ()))

(* [check_and_emit] with every checking option of [opts]. *)
let check_and_emit_opts ?mode opts ~file src =
  check_and_emit ~strict:opts.strict ~runtime_checks:opts.runtime_checks ?mode ~refine:opts.refine ~cache:opts.cache
    ?budget:opts.budget ~deny_assume:opts.deny_assume ~deny_unsafe:opts.deny_unsafe ~send:opts.send ~target:opts.target ~file src

(* Each file is checked on its own: a file whose early phase fails stops there, while the other
   files still report every phase they reach (10 §2). The diagnostics and the summed trust. *)
let check_files opts files =
  let results =
    List.map
      (fun path ->
        let src = read_bytes path in
        let canon =
          let r = Reader.read_string ~file:path src in
          if opts.fmt_check && r.diags = [] then if Fmt.format r <> src then [ not_canonical path src ] else []
          else []
        in
        let a = fst (check_and_emit_opts opts ~file:path src) in
        (a.diags @ canon, a.trust, a.contracts))
      files
  in
  ( Diag.sort (List.concat_map (fun (d, _, _) -> d) results),
    List.fold_left (fun t (_, t', _) -> Diag.add_trust t t') Diag.no_trust results,
    List.fold_left (fun c (_, _, c') -> Contracts.add c c') Contracts.zero results )

(* [result]: a tool's JSON object (10 §3), printed after the diagnostics and before the summary; [result_text]
   its text form, printed the same way in text mode (nl scope's failure path). *)
let print_diags ?result ?result_text ?(trust = Diag.no_trust) ?(contracts = Contracts.zero) opts diags ~elapsed_ms =
  let diags = Diag.sort diags in
  let errors = List.length (List.filter Diag.is_error diags) in
  let warnings = List.length (List.filter (fun (d : Diag.t) -> d.severity = Warning) diags) in
  let shown, suppressed = Diag.truncate ~max:opts.max_diagnostics diags in
  let ok = not (List.exists (blocking opts) diags) in
  match opts.format with
  | Json ->
      List.iter (fun d -> Out.print_endline (Yojson.Safe.to_string (Diag.to_json ~terse:opts.terse d))) shown;
      Option.iter (fun r -> Out.print_endline (Yojson.Safe.to_string r)) result;
      let elapsed_ms = if opts.deterministic then None else Some elapsed_ms in
      Out.print_endline
        (Yojson.Safe.to_string
           (Diag.summary_json ~errors ~warnings ~suppressed ~trust ~contracts:(contracts.fns, contracts.contracted, contracts.refined_types) ~truncated:(suppressed > 0) ?elapsed_ms ~ok ()))
  | Text ->
      List.iter (fun d -> Out.print_endline (Diag.to_text d)) shown;
      Option.iter Out.print_string result_text;
      Out.printf "%d errors, %d warnings%s\n" errors warnings
        ((if suppressed > 0 then Printf.sprintf " (%d suppressed)" suppressed else "") ^ Diag.trust_text trust);
      (* only under --strict, so the plain text (the bench prompts) has no contracts line *)
      if opts.strict then Out.printf "contracts: %d/%d fns, %d refined types\n" contracts.contracted contracts.fns contracts.refined_types

(* 10 §2: 2 is a missing solver (an environment error, like a missing file); 4 is a timeout or
   a resource limit (expand/limit is one) *)
let exit_code diags opts =
  if not (List.exists (blocking opts) diags) then 0
  else if List.exists (fun (d : Diag.t) -> d.code = "refine/solver-missing") diags then 2
  else if List.exists (fun (d : Diag.t) -> d.code = "expand/limit") diags then 4
  else 1

(* ---- nl check --apply machine-applicable (10 §1, §3) ---- *)

(* The node whose reader path is [p]. Fixes are applied without re-pathing in between, so a
   node keeps the path it was read with: an edit finds its target wherever earlier fixes moved
   it, and misses it when an earlier fix deleted or replaced it. *)
let find_by_path (tops : Sexp.top list) p =
  let rec go (sx : Sexp.t) =
    if sx.path = p then Some sx
    else match sx.node with List (_, l) -> List.find_map go l | Atom _ -> None
  in
  List.find_map (fun (t : Sexp.top) -> go t.form) tops

let fresh_nodes ~(at : Loc.pos) ~file text =
  let r = Reader.read_string ~file ("(" ^ text ^ ")") in
  match (r.diags, r.tops) with
  | [], [ { form = { node = List (_, kids); _ }; _ } ] when kids <> [] ->
      let span = { Loc.file; start = at; stop = at } in
      let rec point (s : Sexp.t) : Sexp.t =
        let node = match s.node with List (b, l) -> Sexp.List (b, List.map point l) | a -> a in
        { s with node; span; path = [ -1 ]; origin = None }
      in
      Some (List.map point kids)
  | _ -> None

type op = Rep of Sexp.t list | Del | Ins of Sexp.t list | Nop

(* The reader closes an unclosed list where it stops, so inserting only closers is already
   done in the tree (10 §4: parse/unbalanced-paren's machine fix). *)
let closers_only s =
  String.exists (fun c -> String.contains ")]}" c) s && String.for_all (fun c -> String.contains ")]} \t\n" c) s

let resolve (tops : Sexp.top list) (fix : Diag.fix) =
  let one = function
    | Diag.Replace { file; path; replace } ->
        Option.bind (find_by_path tops path) (fun (n : Sexp.t) ->
            Option.map (fun ns -> (path, Rep ns)) (fresh_nodes ~at:n.span.start ~file replace))
    | Insert_after { file; path; insert_after } ->
        Option.bind (find_by_path tops path) (fun (n : Sexp.t) ->
            if closers_only insert_after then Some (path, Nop)
            else Option.map (fun ns -> (path, Ins ns)) (fresh_nodes ~at:n.span.stop ~file insert_after))
    | Delete { path; _ } -> Option.map (fun _ -> (path, Del)) (find_by_path tops path)
  in
  let ops = List.map one fix.edits in
  if fix.edits <> [] && List.for_all Option.is_some ops then Some (List.map Option.get ops) else None

(* All edits of one fix at once, each at its original path (10 §1). *)
let apply_ops ops (tops : Sexp.top list) =
  let rec kids l =
    List.concat_map
      (fun (k : Sexp.t) ->
        match List.assoc_opt k.path ops with
        | Some (Rep ns) -> ns
        | Some Del -> []
        | Some (Ins ns) -> descend k :: ns
        | Some Nop | None -> [ descend k ])
      l
  and descend (k : Sexp.t) = match k.node with List (b, l) -> { k with node = List (b, kids l) } | Atom _ -> k in
  List.concat_map
    (fun (t : Sexp.top) ->
      match List.assoc_opt t.form.path ops with
      | Some (Rep ns) -> List.map (fun form -> { t with form }) ns
      | Some Del -> []
      | Some (Ins ns) ->
          { t with form = descend t.form } :: List.map (fun form -> { Sexp.form; broken = false }) ns
      | Some Nop | None -> [ { t with form = descend t.form } ])
    tops

(* [fixes]: (root_cause_id, fix) in diagnostic order. A fix whose target path no longer exists
   (an earlier fix deleted or replaced it) or whose text does not read is skipped. Returns the
   re-pathed result and the ids of the fixes applied, without duplicates. *)
let apply_fixes (r : Reader.result) (fixes : (string * Diag.fix) list) : Reader.result * string list =
  let tops, ids =
    List.fold_left
      (fun (tops, ids) (id, fix) ->
        match resolve tops fix with
        | Some ops -> (apply_ops ops tops, if List.mem id ids then ids else id :: ids)
        | None -> (tops, ids))
      (r.tops, []) fixes
  in
  let tops = List.mapi (fun i (t : Sexp.top) -> { t with form = Sexp.repath [ i ] t.form }) tops in
  ({ Reader.tops; diags = [] }, List.rev ids)

let first_machine (d : Diag.t) = List.find_opt (fun (f : Diag.fix) -> f.applicability = Machine) d.fixes

(* Post-expansion diagnostics give source top indices but positions inside the expanded top
   (Driver.analyse). An edit is only trusted where both trees agree: the source node at its
   path and the expanded node at the same path have the same span. *)
let coordinates_agree (r : Reader.result) ~file ~module_name (fix : Diag.fix) =
  let ex = Expand.expand_program ~file ~known_globals:[] ~module_name r.tops in
  let pairs = List.combine ex.tops ex.sources in
  let edit_path = function Diag.Replace { path; _ } | Insert_after { path; _ } | Delete { path; _ } -> path in
  List.for_all
    (fun e ->
      match edit_path e with
      | i :: rest -> (
          match Option.bind (List.nth_opt r.tops i) (fun (t : Sexp.top) -> subtree t.form rest) with
          | None -> false
          | Some (s : Sexp.t) ->
              List.exists
                (fun ((t : Sexp.top), j) ->
                  j = i
                  && match subtree t.form rest with
                     | Some (x : Sexp.t) -> x.span.start.off = s.span.start.off && x.span.stop.off = s.span.stop.off
                     | None -> false)
                pairs)
      | [] -> false)
    fix.edits

(* A reader error without a machine fix: the reader dropped text, so the file is not rewritten.
   Warnings never block. *)
let reader_blocks ds = List.exists (fun d -> Diag.is_error d && first_machine d = None) ds

(* One file: its machine-applicable fixes, applied and written. A file with a reader error that
   has no machine fix is left alone (the reader dropped text that Fmt would not write back). *)
let apply_file opts path =
  let src = read_bytes path in
  let r = Reader.read_string ~file:path src in
  if reader_blocks r.diags then ([], [])
  else
    let a, _ = check_and_emit_opts opts ~file:path src in
    let module_name = module_name_of path in
    (* a fix with an edit in macro output is skipped and reported with the call site to edit *)
    let in_macro (d : Diag.t) (f : Diag.fix) =
      List.find_map (fun e -> List.assoc_opt (Diag.edit_path e) d.edit_origins) f.edits
    in
    let fixes, skipped =
      List.partition_map
        (fun (d : Diag.t) ->
          match first_machine d with
          | Some f -> (
              match in_macro d f with
              | Some (_, call_path) -> Right (Some (d.root_cause_id, call_path))
              | None when Diag.phase d = "parse" || coordinates_agree r ~file:path ~module_name f -> Left (d.root_cause_id, f)
              | None -> Right None)
          | None -> Right None)
        a.diags
    in
    let skipped =
      List.fold_left (fun acc x -> match x with Some s when not (List.mem s acc) -> acc @ [ s ] | _ -> acc) [] skipped
    in
    let r', ids = apply_fixes r fixes in
    if ids <> [] then (
      let out = Fmt.format r' in
      if out <> src then Out_channel.with_open_bin path (fun oc -> output_string oc out));
    (ids, skipped)

(* 10 §3: {"applied":[ids]} (text: "applied: ids"), plus the fixes skipped because they edit
   macro output ("skipped", text: one line each), then the recheck of every file. *)
let skip_reason = "path is in macro output"

let apply_files opts files ~elapsed_ms =
  let results = List.map (apply_file opts) files in
  let ids = List.concat_map fst results and skipped = List.concat_map snd results in
  let path_text p = "[" ^ String.concat "," (List.map string_of_int p) ^ "]" in
  (match opts.format with
  | Json ->
      let skipped_json =
        if skipped = [] then []
        else
          [ ( "skipped",
              `List
                (List.map
                   (fun (id, cp) ->
                     `Assoc [ ("id", `String id); ("reason", `String skip_reason); ("call_path", Diag.path_json cp) ])
                   skipped) ) ]
      in
      Out.print_endline
        (Yojson.Safe.to_string (`Assoc (("applied", `List (List.map (fun i -> `String i) ids)) :: skipped_json)))
  | Text ->
      Out.print_endline (String.concat " " ("applied:" :: ids));
      List.iter
        (fun (id, cp) -> Out.printf "skipped %s: %s; edit the call site at %s\n" id skip_reason (path_text cp))
        skipped);
  let diags, trust, contracts = check_files opts files in
  print_diags ~trust ~contracts opts diags ~elapsed_ms:(elapsed_ms ());
  exit_code diags opts
