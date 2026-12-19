(* The expansion driver (08 §2.3, §2.4, §4.1): outside-in, hygienic, module-scoped.

   Path spaces (10 §1). Diagnostic paths, [step.path] and the call path in a node's
   [origin] are SOURCE (pre-expansion) coordinates, because that is where an agent edits:
   top-level index as read, and positions inside a form as they stand when the use is
   expanded. Only the [path] fields of the returned tree are OUTPUT coordinates (every
   top is re-pathed at the end, after defmacros are removed and splices flattened), so
   the two differ once a defmacro or splice precedes a form. *)

open Core_walk

type step = { macro : string; path : int list; clause : int; depth : int; input : Sexp.t; output : Sexp.t }
type result = {
  tops : Sexp.top list;
  sources : int list;  (* per output top, the index of the source top it came from (a splice: its call) *)
  macros : Macro.t list;
  steps : step list;
  diags : Diag.t list;
  marks : (int * (string * string list)) list;
      (* mark -> (macro, module path of its definition under the file module) that introduced it *)
  all_macros : Macro.t list;  (* every macro defined in the file, modules included, in definition order *)
  derived : (int * string * string) list;
      (* (output top index, type name, deriver) per derived form, in order; a form derived inside a
         module gives the index of the top-level form that contains it *)
  source_forms : Sexp.t list;
      (* per output top, the form before output re-pathing: nodes carry SOURCE paths, derived
         forms paths under their (derive ..) clause (Driver.analyse) *)
}
type limits = { max_depth : int; max_steps : int }

let default_limits = { max_depth = 128; max_steps = 100_000 }

let prelude =
  let parsed =
    lazy
      (let r = Reader.read_string ~file:"prelude/prelude.nl" Prelude_src.prelude in
       let msgs ds = String.concat "; " (List.map (fun (d : Diag.t) -> d.code ^ ": " ^ d.message) ds) in
       if r.diags <> [] then failwith ("prelude: " ^ msgs r.diags);
       List.map
         (fun top ->
           match Macro.parse ~known_globals:[] ~module_path:[ "Prelude" ] top with
           | Ok m -> (match Mmatch.validate_usage m with [] -> m | ds -> failwith ("prelude: " ^ msgs ds))
           | Error ds -> failwith ("prelude: " ^ msgs ds))
         r.tops)
  in
  fun () -> Lazy.force parsed

(* A module's macro table. [exports = None]: no sig, every macro is exported. *)
type table = {
  mutable defs : Macro.t list;  (* reverse definition order *)
  mutable globals : string list;  (* fn/val names defined so far *)
  exports : string list option;
  sig_form : Sexp.t option;
}

type frame = { fmacro : string; fspan : Loc.span; fpath : int list }

type st = {
  limits : limits;
  known_globals : string list;
  mutable rdiags : Diag.t list;  (* reverse emission order *)
  mutable rsteps : step list;  (* reverse *)
  mutable nsteps : int;
  mutable next_mark : int;
  mutable modules : (string * table) list;  (* modules completed so far in this file *)
  mutable exhausted : bool;  (* the per-program steps limit fired *)
  mark_env : (int, Macro.t list list) Hashtbl.t;
      (* mark -> macros visible where the macro that introduced it was defined ([] = prelude) *)
  mutable def_env : (Macro.t * Macro.t list list) list;  (* macro -> macros visible at its definition *)
  mutable rmarks : (int * (string * string list)) list;  (* see [result.marks] *)
  stubs : bool;  (* derived forms become (derived T d) stubs (nl expand without --derive) *)
  mutable rderived : (Sexp.t * string * string) list;  (* (generated or stub form, type, deriver), reverse *)
  file : string;  (* the file expanded: sql-queries resolves its policy from the file's imports *)
  src_tops : Sexp.top list;  (* the whole file's tops as read (also when a prefix is expanded: nl expand --node) *)
  mutable sql_names : (string * (Loc.span * int list)) list;  (* every (query NAME ..) of the file's sql-queries forms so far *)
}

type ctx = { st : st; tables : table list; (* innermost first *) mpath : string list; frames : frame list }
type scope = (string * int option) list  (* local binders in scope *)

exception Limit of Diag.t * [ `Depth | `Steps ]

(* ---- diagnostics ---- *)

(* A node made by a template has no user-written span: report it at the outermost use site. *)
let site ctx (sx : Sexp.t) =
  match (sx.origin, List.rev ctx.frames) with Some _, outer :: _ -> outer.fspan | _ -> sx.span

let report ctx ?secondary ?fixes code (sx : Sexp.t) msg =
  ctx.st.rdiags <- Diag.make ~code ~span:(site ctx sx) ~path:sx.path ?secondary ?fixes msg :: ctx.st.rdiags

let emit ctx d = ctx.st.rdiags <- d :: ctx.st.rdiags

(* (lint-allow NAME "reason") on a type, fn, val, sig val or record field: the
   name is one of the suppressible lints in [lint_names] (lint/unmarked-request and lint/ambient-clock are not), the reason
   a string. Checked on the declaration form [sx], on the members of an (and ..) group and on the
   fields of a (record ..) definition. *)
let lint_names = [ "bool-pair"; "unrefined-int"; "phantom-alias"; "float-money"; "float-time"; "shell-argv"; "secret-literal";
    "default-on-parse-failure"; "catch-discarded-at-init"; "silent-drop"; "vacuous-guard"; "variant-eq";
    "float-eq"; "epsilon-compare"; "wildcard-sum-arm"; "sentinel-zero"; "unused-field"; "float-clock";
    "sql-like-param"; "sql-write-reads"; "sql-blind-write"; "sql-status-write"; "ui-wildcard-action"; "unkeyed-response"; "unkeyed-write"; "duration-compare"; "ui-impure-update"; "ui-update-root";
    "unbounded-global-table"; "unbounded-read"; "request-keyed-table"; "nested-lock"; "split-critical-section"; "flight-reentrant"; "quota-per-call"; "consume-once" ]

let check_lint_allows ctx (sx : Sexp.t) =
  let check (a : Sexp.t) =
    match a.node with
    | List (Paren, k :: kids) when Sexp.ident_name k = Some "lint-allow" -> (
        match kids with
        | [ { node = Atom (Ident, n); _ }; { node = Atom (String, _); _ } ] when List.mem n lint_names -> ()
        | _ ->
            let msg =
              match kids with
              | { node = Atom (Ident, n); _ } :: _ when not (List.mem n lint_names) -> Printf.sprintf "`%s` is not a lint; see 10 §4" n
              | _ -> "malformed `lint-allow`: expected (lint-allow NAME \"reason\") on a type head, record field, fn or val; see 10 §4"
            in
            (* the message stays short (160-byte cap); the whole NAME list is in the fix title and the code's explanation *)
            report ctx "expand/bad-form" a
              ~fixes:[ { Diag.title = "write " ^ String.concat " or " (List.map (fun n -> Printf.sprintf "(lint-allow %s \"reason\")" n) lint_names); applicability = Hint; kind = None; cls = Local; edits = [] } ]
              msg)
    | _ -> ()
  in
  let rec go (f : Sexp.t) =
    match f.node with
    | List (Paren, _ :: kids) ->
        List.iter
          (fun (k : Sexp.t) ->
            check k;
            (match k.node with
             | List (Paren, r :: fields) when Sexp.ident_name r = Some "record" ->
                 List.iter
                   (fun (fl : Sexp.t) ->
                     match fl.node with
                     | List (Paren, _ :: _ :: _ :: attrs) -> List.iter check attrs
                     | _ -> ())
                   fields
             | _ -> ());
            if (match k.node with List (Paren, a :: _) -> Sexp.ident_name a = Some "and" | _ -> false) then go k)
          kids
    | _ -> ()
  in
  go sx

(* ---- helpers ---- *)

let with_kids (sx : Sexp.t) kids =
  match sx.node with List (br, _) -> { sx with node = List (br, kids) } | Atom _ -> sx

let head_is name (s : Sexp.t) =
  match s.node with List (Paren, h :: _) -> Sexp.ident_name h = Some name | _ -> false

let is_bound scope (a : Sexp.t) =
  match Sexp.ident_name a with Some n -> List.mem (n, a.mark) scope | None -> false

(* Bring [atoms] into scope, reporting core-form and prelude-macro shadowing. *)
let bind ?(values = true) ctx scope (atoms : Sexp.t list) =
  List.fold_left
    (fun scope (a : Sexp.t) ->
      match Sexp.ident_name a with
      | None -> scope
      | Some n ->
          if List.mem n Macro.core_forms then
            report ctx "expand/core-form-shadowed" a (Printf.sprintf "`%s` is a core form and cannot be bound" n)
          else if values && a.mark = None && List.mem n Macro.prelude_macros then
            report ctx "expand/prelude-shadowed" a
              (Printf.sprintf "binding `%s` shadows the prelude macro `%s` in its scope" n n);
          if values then (n, a.mark) :: scope else scope)
    scope atoms

let rec set_origin o (t : Sexp.t) =
  let node = match t.node with List (b, l) -> Sexp.List (b, List.map (set_origin o) l) | a -> a in
  { t with node; origin = Some o }

let find_macro name (defs : Macro.t list) = List.find_opt (fun (m : Macro.t) -> m.name = name) defs

type resolution = Macro of Macro.t | Unexported of string * string * table | Not_macro

let resolve ctx scope (h : Sexp.t) =
  match Sexp.ident_name h with
  | None -> Not_macro
  | Some _ when is_bound scope h -> Not_macro
  | Some name -> (
      let qualified =
        match String.rindex_opt name '.' with
        | Some i when i > 0 && i < String.length name - 1 ->
            Some (String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1))
        | _ -> None
      in
      match qualified with
      | Some (mn, m) -> (
          match List.assoc_opt mn ctx.st.modules with
          | Some t -> (
              match find_macro m t.defs with
              | Some mac -> (
                  match t.exports with
                  | Some l when not (List.mem m l) -> Unexported (mn, m, t)
                  | _ -> Macro mac)
              | None -> Not_macro)
          | None -> Not_macro)
      | None -> (
          (* definition-site resolution: a template identifier resolves in the defining module *)
          let visible =
            match Option.bind h.mark (Hashtbl.find_opt ctx.st.mark_env) with
            | Some v -> v
            | None -> List.map (fun t -> t.defs) ctx.tables
          in
          match List.find_map (find_macro name) (visible @ [ prelude () ]) with
          | Some m -> Macro m
          | None -> Not_macro))

let unexported ctx sx mn m t =
  let edits =
    match t.sig_form with
    | Some ({ node = List (_, kids); _ } as s) ->
        let last = List.nth kids (List.length kids - 1) in
        [ Diag.Insert_after { file = s.span.file; path = last.path; insert_after = Printf.sprintf "(macro %s)" m } ]
    | _ -> []
  in
  report ctx "expand/unknown-macro" sx
    ~fixes:
      [ { title = Printf.sprintf "add (macro %s) to %s's sig" m mn; applicability = Maybe; kind = None; cls = Structural; edits } ]
    (Printf.sprintf "macro `%s` is not exported by `%s`" m mn)

let limit_diag frames msg =
  let chain = List.rev frames in
  let n = List.length chain in
  let shown = if n <= 13 then chain else List.filteri (fun i _ -> i < 3 || i >= n - 10) chain in
  let outer = List.hd chain in
  Diag.make ~code:"expand/limit" ~span:outer.fspan ~path:outer.fpath
    ~secondary:(List.map (fun f -> (f.fspan, f.fpath, "in expansion of " ^ f.fmacro)) shown)
    msg

let is_shape_mismatch e =
  (e <> "" && e.[0] = ':') || String.ends_with ~suffix:" list" e

(* Expand the macro use [sx] (at path P) with [m], then hand the result to [k] with the new
   frame pushed; [fail] gives the value for a use that cannot be expanded. *)
let expand_use ctx scope (sx : Sexp.t) (m : Macro.t) ~fail ~k =
  let st = ctx.st in
  let p = sx.path in
  (* Re-examining a macro's output at the call path itself (tail position: `->`, `cond`) is
     iteration, not nesting: it replaces the innermost frame, so only a use strictly inside a
     produced form adds depth. Every expansion still counts toward the steps budget. *)
  let frame = { fmacro = m.name; fspan = site ctx sx; fpath = p } in
  let frames = match ctx.frames with f :: rest when f.fpath = p -> frame :: rest | fs -> frame :: fs in
  let depth = List.length frames in
  if depth > st.limits.max_depth then
    raise
      (Limit
         ( limit_diag frames
             (Printf.sprintf "expansion of `%s` exceeded the depth limit of %d nested expansions" m.name
                st.limits.max_depth),
           `Depth ));
  st.nsteps <- st.nsteps + 1;
  if st.nsteps > st.limits.max_steps then
    raise
      (Limit
         ( limit_diag frames
             (Printf.sprintf "expansion of `%s` exceeded the limit of %d expansion steps" m.name st.limits.max_steps),
           `Steps ));
  let same_binding lit (atom : Sexp.t) = Sexp.ident_name atom = Some lit && not (is_bound scope atom) in
  let rec first i mms = function
    | [] -> Error (List.rev mms)
    | (c : Macro.clause) :: rest -> (
        match Mmatch.match_clause ~literals:m.literals ~same_binding c.pat sx with
        | Ok env -> Ok (i, c, env)
        | Error mm -> first (i + 1) (mm :: mms) rest)
  in
  match first 1 [] m.clauses with
  | Error mms ->
      let msg =
        match
          List.find_opt
            (fun (mm : Mmatch.mismatch) -> mm.arg_index > 0 && mm.found <> None && is_shape_mismatch mm.expected)
            mms
        with
        | Some { arg_index; expected; found = Some f } ->
            Printf.sprintf "argument %d of `%s`: expected %s, found %s" arg_index m.name expected (Sexp.to_string f)
        | _ -> Printf.sprintf "no clause of `%s` matches; usage: %s" m.name m.usage
      in
      report ctx "expand/bad-shape" sx
        ~fixes:[ { title = "usage: " ^ m.usage; applicability = Hint; kind = None; cls = Local; edits = [] } ]
        msg;
      fail sx
  | Ok (i, c, env) -> (
      let mark = st.next_mark in
      st.next_mark <- mark + 1;
      Hashtbl.replace st.mark_env mark
        (match List.find_opt (fun (m', _) -> m' == m) st.def_env with Some (_, v) -> v | None -> []);
      (let inner = match m.def_module with _ :: rest -> rest | [] -> [] in
       st.rmarks <- (mark, (String.concat "." (inner @ [ m.name ]), inner)) :: st.rmarks);
      match Mmatch.instantiate env ~mark (set_origin (m.name, p) c.tmpl) with
      | exception Invalid_argument msg -> report ctx "expand/bad-shape" sx msg; fail sx
      | out ->
          let out = Sexp.repath p out in
          st.rsteps <- { macro = m.name; path = p; clause = i; depth; input = sx; output = out } :: st.rsteps;
          k { ctx with frames } out)

(* ---- expression walk ---- *)

let rec expr ctx scope (sx : Sexp.t) : Sexp.t =
  match sx.node with
  | Atom _ | List (Paren, []) -> sx
  | List (Square, l) -> with_kids sx (List.map (expr ctx scope) l)
  | List (Brace, l) ->
      let alt = List.mapi (fun i a -> if i mod 2 = 1 then expr ctx scope a else a) in
      with_kids sx
        (match l with
        | r :: w :: rest when Sexp.ident_name w = Some "with" -> expr ctx scope r :: w :: alt rest
        | _ -> alt l)
  | List (Paren, h :: args) -> (
      match resolve ctx scope h with
      | Macro m -> expand_use ctx scope sx m ~fail:Fun.id ~k:(fun ctx out -> expr ctx scope out)
      | Unexported (mn, m, t) -> unexported ctx sx mn m t; sx
      | Not_macro -> (
          match Sexp.ident_name h with
          | None -> with_kids sx (List.map (expr ctx scope) (h :: args))
          | Some name -> core ctx scope sx name h args))

(* Children of a non-macro list headed by identifier [name], walked per [Core_walk.slots]. *)
and core ctx scope sx name h args =
  let n = List.length args in
  let by_slots ?(from = 1) scope l =
    List.mapi
      (fun i a -> match slots ~arity:n name (from + i) with Expr -> expr ctx scope a | _ -> a)
      l
  in
  let rebuild kids = with_kids sx (h :: kids) in
  let generic () = rebuild (by_slots scope args) in
  match (name, args) with
  | "splice", _ ->
      report ctx "expand/bad-shape" sx "`splice` is only allowed as top-level macro output"; sx
  | "defmacro", _ ->
      report ctx "expand/defmacro-position" sx "`defmacro` must appear at module top level";
      { sx with node = List (Paren, []) }
  | ("fn" | "lemma"), nm :: ps :: rest ->
      let scope = bind ctx scope (binders (rebuild [ nm; ps ])) in
      rebuild (nm :: ps :: by_slots ~from:3 scope rest)
  | "val", nm :: rest ->
      ignore (bind ctx scope [ nm ]);
      rebuild (nm :: by_slots ~from:2 scope rest)
  | "type", _ ->
      ignore (bind ~values:false ctx scope (binders sx));
      sx
  | "lambda", ps :: rest ->
      let scope = bind ctx scope (params ps) in
      rebuild (ps :: List.map (expr ctx scope) rest)
  | ("let" | "let?"), ({ node = List (Paren, bl); _ } as bs) :: rest ->
      let scope, bl =
        List.fold_left_map
          (fun scope (b : Sexp.t) ->
            match b.node with
            | List (Paren, [ p; e ]) ->
                let e = expr ctx scope e in
                (bind ctx scope (pattern_vars p), with_kids b [ p; e ])
            | _ -> (scope, b))
          scope bl
      in
      rebuild (with_kids bs bl :: List.map (expr ctx scope) rest)
  | "letrec", ({ node = List (Paren, fl); _ } as fs) :: rest ->
      let names =
        List.concat_map (fun (f : Sexp.t) -> match f.node with List (Paren, nm :: _) -> ident_atom nm | _ -> []) fl
      in
      let scope = bind ctx scope names in
      let fl =
        List.map
          (fun (f : Sexp.t) ->
            match f.node with
            | List (Paren, nm :: ps :: body) ->
                let scope = bind ctx scope (params ps) in
                with_kids f (nm :: ps :: List.map (expr ctx scope) body)
            | _ -> f)
          fl
      in
      rebuild (with_kids fs fl :: List.map (expr ctx scope) rest)
  | "match", e :: clauses ->
      let clause (c : Sexp.t) =
        match c.node with
        | List (Paren, [ p; ({ node = List (Paren, [ w; g ]); _ } as guard); body ]) when Sexp.ident_name w = Some "when" ->
            let scope = bind ctx scope (pattern_vars p) in
            with_kids c [ p; with_kids guard [ w; expr ctx scope g ]; expr ctx scope body ]
        | List (Paren, [ p; body ]) ->
            let scope = bind ctx scope (pattern_vars p) in
            with_kids c [ p; expr ctx scope body ]
        | _ -> c
      in
      rebuild (expr ctx scope e :: List.map clause clauses)
  | "property", nm :: ({ node = List (Paren, bl); _ } as bs) :: rest ->
      let xs, bl =
        List.split
          (List.map
             (fun (b : Sexp.t) ->
               match b.node with
               | List (Paren, [ x; g ]) -> (ident_atom x, with_kids b [ x; expr ctx scope g ])
               | _ -> ([], b))
             bl)
      in
      let scope = bind ctx scope (List.concat xs) in
      rebuild (nm :: with_kids bs bl :: List.map (expr ctx scope) rest)
  | "parallel", pool :: (_ :: _ as rest) ->
      let mid = List.filteri (fun i _ -> i < List.length rest - 1) rest in
      let body = List.nth rest (List.length rest - 1) in
      let xs, mid =
        List.split
          (List.map
             (fun (b : Sexp.t) ->
               match b.node with
               | List (Paren, [ x; e ]) -> (ident_atom x, with_kids b [ x; expr ctx scope e ])
               | _ -> ([], b))
             mid)
      in
      let body = expr ctx (bind ctx scope (List.concat xs)) body in
      rebuild ((expr ctx scope pool :: mid) @ [ body ])
  | ("module" | "functor"), _ -> sx  (* only meaningful at top level *)
  | "sql-queries", _ ->
      (* a core form of the top level only, never an unbound name *)
      emit ctx (Sql_build.top_level_only sx);
      { sx with node = List (Paren, []) }
  | _ -> generic ()

(* ---- top-level walk ---- *)

(* The depth limit drops the one top form; the steps limit is per program: reported once,
   after which the remaining forms pass through unexpanded. *)
let rec top ctx scope (sx : Sexp.t) : scope * Sexp.t list =
  if ctx.st.exhausted then (scope, [ sx ])
  else
    match top_inner ctx scope sx with
    | r -> r
    | exception Limit (d, kind) ->
        emit ctx d;
        if kind = `Steps then ctx.st.exhausted <- true;
        (scope, [])

and top_list ctx scope l =
  let scope, out = List.fold_left_map (fun scope f -> top ctx scope f) scope l in
  (scope, List.concat out)

and top_inner ctx scope (sx : Sexp.t) : scope * Sexp.t list =
  match sx.node with
  | List (Paren, (h :: args)) when Sexp.ident_name h <> None -> (
      match resolve ctx scope h with
      | Macro m ->
          expand_use ctx scope sx m ~fail:(fun sx -> (scope, [ sx ])) ~k:(fun ctx out -> top_inner ctx scope out)
      | Unexported (mn, m, t) -> unexported ctx sx mn m t; (scope, [ sx ])
      | Not_macro -> (
          let table = List.hd ctx.tables in
          match (Option.get (Sexp.ident_name h), args) with
          | "defmacro", _ -> defmacro ctx sx; (scope, [])
          | "splice", _ when ctx.frames = [] ->
              report ctx "expand/bad-shape" sx "`splice` is only allowed as macro output";
              (scope, [])
          | "splice", _ ->
              let scope, out = List.fold_left_map (fun scope f -> top_inner ctx scope f) scope args in
              (scope, List.concat out)
          | ("module" | "functor"), nm :: rest ->
              let params, rest =
                match (Sexp.ident_name h, rest) with
                | Some "functor", p :: r -> ([ functor_params ctx p ], r)
                | _ -> ([], rest)
              in
              let sig_form, body =
                match rest with s :: b when head_is "sig" s -> (Some (sig_form ctx s), b) | _ -> (None, rest)
              in
              let exports =
                Option.map
                  (fun (s : Sexp.t) ->
                    match s.node with
                    | List (_, _ :: items) ->
                        List.filter_map
                          (fun (i : Sexp.t) ->
                            match i.node with
                            | List (Paren, [ k; x ]) when Sexp.ident_name k = Some "macro" -> Sexp.ident_name x
                            | _ -> None)
                          items
                    | _ -> [])
                  sig_form
              in
              let t = { defs = []; globals = []; exports; sig_form } in
              let mname = Option.value (Sexp.ident_name nm) ~default:"_" in
              let inner = { ctx with tables = t :: ctx.tables; mpath = ctx.mpath @ [ mname ] } in
              let _, body = top_list inner scope body in
              if Sexp.ident_name h = Some "module" then ctx.st.modules <- (mname, t) :: ctx.st.modules;
              (scope, [ with_kids sx ((h :: nm :: params) @ Option.to_list sig_form @ body) ])
          | "type", _ ->
              check_lint_allows ctx sx;
              let sx = expand_defaults ctx scope (expr ctx scope sx) in
              let defs = derive ctx sx in
              let scope =
                List.fold_left
                  (fun scope (f : Sexp.t) ->
                    match f.node with
                    | List (Paren, k :: nm :: _) when Sexp.ident_name k = Some "fn" -> (
                        match Sexp.ident_name nm with
                        | Some n -> table.globals <- n :: table.globals; (n, None) :: scope
                        | None -> scope)
                    | _ -> scope)
                  scope defs
              in
              (scope, sx :: defs)
          | "sig", _ -> (scope, [ sig_form ctx sx ])
          | "sql-queries", _ -> (scope, sql_queries ctx sx)
          | ("fn" | "val" | "lemma"), nm :: _ ->
              check_lint_allows ctx sx;
              let sx = expr ctx scope sx in
              (match Sexp.ident_name nm with Some n -> table.globals <- n :: table.globals | None -> ());
              (* a module-level definition shadows a macro of the same name in later forms *)
              ((match Sexp.ident_name nm with Some n -> (n, nm.mark) :: scope | None -> scope), [ sx ])
          | _ -> (scope, [ expr ctx scope sx ])))
  | List _ -> (scope, [ expr ctx scope sx ])
  | Atom _ -> (scope, [ sx ])

(* Sig items (type t (derive ..)) become the type plus the derived functions' declarations
   (08 §3.4): in a named (sig Name ..), an inline (sig ..) and functor parameter sigs. *)
and sig_form ctx (sx : Sexp.t) =
  match sx.node with
  | List (Paren, s :: rest) ->
      let name, items = match rest with ({ node = Atom _; _ } as n) :: items -> ([ n ], items) | items -> ([], items) in
      let items =
        List.concat_map
          (fun it ->
            check_lint_allows ctx it;
            let out, ds = Derive.sig_items it in
            List.iter (emit ctx) ds;
            out)
          items
      in
      with_kids sx ((s :: name) @ items)
  | _ -> sx

and functor_params ctx (ps : Sexp.t) =
  match ps.node with
  | List (Paren, l) ->
      with_kids ps
        (List.map
           (fun (p : Sexp.t) ->
             match p.node with
             | List (Paren, [ x; c; se ]) when head_is "sig" se -> with_kids p [ x; c; sig_form ctx se ]
             | _ -> p)
           l)
  | _ -> ps

(* The (default e) attributes of a record's fields are expressions: expand macro calls in them
   before deriving, so the splice into a decoder is already core (08 §3.3). *)
and expand_defaults ctx scope (sx : Sexp.t) : Sexp.t =
  let field (f : Sexp.t) =
    match f.node with
    | List (Paren, kids) ->
        with_kids f
          (List.map
             (fun (a : Sexp.t) ->
               match a.node with
               | List (Paren, [ d; e ]) when Sexp.ident_name d = Some "default" -> with_kids a [ d; expr ctx scope e ]
               | _ -> a)
             kids)
    | _ -> f
  in
  let rec walk (s : Sexp.t) =
    match s.node with
    | List (Paren, h :: fs) when Sexp.ident_name h = Some "record" -> with_kids s (h :: List.map field fs)
    | List (_, l) -> with_kids s (List.map walk l)
    | Atom _ -> s
  in
  walk sx

(* A type form with (derive ..) clauses: the derived definitions (08 §3), each with a fresh mark
   and one step (macro derive/D, at the clause that names D), pathed under that clause in source
   coordinates and tagged with that origin; under [stubs], one (derived T D) per type and deriver. *)
and derive ctx (sx : Sexp.t) : Sexp.t list =
  if not (Derive.has_derive sx) then []
  else
    let st = ctx.st in
    let fresh_mark () =
      let m = st.next_mark in
      st.next_mark <- m + 1;
      Hashtbl.replace st.mark_env m [];
      m
    in
    let items, ds = Derive.expand_type_items ~fresh_mark sx in
    List.iter (emit ctx) ds;
    let inner = match ctx.mpath with _ :: r -> r | [] -> [] in
    let n_clause (c : Sexp.t) = match c.node with List (_, l) -> List.length l | Atom _ -> 0 in
    let forms =
      List.mapi
        (fun k (it : Derive.item) ->
          let macro = "derive/" ^ it.deriver in
          st.rmarks <- (it.mark, (macro, inner)) :: st.rmarks;
          let out = set_origin (macro, it.clause.path) (Sexp.repath (it.clause.path @ [ n_clause it.clause + k ]) it.form) in
          st.rsteps <- { macro; path = it.clause.path; clause = 0; depth = 0; input = sx; output = out } :: st.rsteps;
          (it, out))
        items
    in
    if not st.stubs then (
      List.iter (fun ((it : Derive.item), out) -> st.rderived <- (out, it.type_name, it.deriver) :: st.rderived) forms;
      List.map snd forms)
    else
      (* one stub per run of forms of the same type and deriver *)
      let rec runs = function
        | [] -> []
        | ((it : Derive.item), (out : Sexp.t)) :: rest ->
            let rest' =
              let rec drop = function
                | ((j : Derive.item), _) :: r when j.type_name = it.type_name && j.deriver = it.deriver -> drop r
                | r -> r
              in
              drop rest
            in
            let stub =
              { (Derive.stub ~type_name:it.type_name ~deriver:it.deriver) with path = out.path; span = it.name_at.span }
            in
            let stub = set_origin ("derive/" ^ it.deriver, it.clause.path) (Sexp.repath out.path stub) in
            st.rderived <- (stub, it.type_name, it.deriver) :: st.rderived;
            stub :: runs rest'
      in
      runs forms

(* A top-level (sql-queries ..) of the file module (not in a module, not in macro output) is
   resolved against the policy its file imports and validated; per (query ..) one step (macro
   sql-queries, at the query's source path) whose output, and every item, carries the origin
   ("sql-queries", that path). The items are the query's module; the principal module carries the
   origin of the (principal ..) clause and records no step. The generated (derive sql-row) types are
   derived here, in the same pass, and every derived form takes the query's origin (no derive/ origin,
   no stub). *)
and sql_queries ctx (sx : Sexp.t) : Sexp.t list =
  let st = ctx.st in
  if ctx.frames <> [] || List.length ctx.mpath <> 1 then (
    (match Sql_build.parse ~top:false sx with Error ds -> List.iter (emit ctx) ds | Ok _ -> ());
    [])
  else
    let per_query, ds, names = Sql_build_expand.expand ~file:st.file ~tops:st.src_tops ~seen:st.sql_names sx in
    st.sql_names <- st.sql_names @ names;
    List.iter (emit ctx) ds;
    let kids = match sx.node with List (_, l) -> l | Atom _ -> [] in
    let fresh_mark () =
      let m = st.next_mark in
      st.next_mark <- m + 1;
      Hashtbl.replace st.mark_env m [];
      m
    in
    (* a module's (type .. (derive ..)) members followed by their derived forms, nested modules alike *)
    let rec derive_in mpath (it : Sexp.t) : Sexp.t =
      match it.node with
      | List (Paren, h :: (nm :: _ as rest)) when Sexp.ident_name h = Some "module" ->
          let mpath = mpath @ Option.to_list (Sexp.ident_name nm) in
          with_kids it (h :: List.concat_map (fun (m : Sexp.t) ->
            match m.node with
            | List (Paren, k :: _) when Sexp.ident_name k = Some "type" && Derive.has_derive m ->
                let items, dds = Derive.expand_type_items ~fresh_mark m in
                List.iter (emit ctx) dds;
                m :: List.map (fun (d : Derive.item) -> st.rmarks <- (d.mark, ("derive/" ^ d.deriver, mpath)) :: st.rmarks; d.form) items
            | List (Paren, k :: _) when Sexp.ident_name k = Some "module" -> [ derive_in mpath m ]
            | _ -> [ m ]) rest)
      | _ -> it
    in
    List.concat_map
      (fun (qpath, items) ->
        let o = ("sql-queries", qpath) in
        let input = match List.find_opt (fun (k : Sexp.t) -> k.path = qpath) kids with Some q -> q | None -> sx in
        let n = match input.node with List (_, l) -> List.length l | Atom _ -> 0 in
        let items = List.mapi (fun k it -> set_origin o (Sexp.repath (qpath @ [ n + k ]) (derive_in [] it))) items in
        let is_query = match input.node with List (Paren, h :: _) -> Sexp.ident_name h = Some "query" | _ -> false in
        if is_query then (
          let output = match items with [ it ] -> it | _ -> set_origin o (Sexp.repath qpath (with_kids { input with node = List (Paren, []) } items)) in
          st.rsteps <- { macro = "sql-queries"; path = qpath; clause = 0; depth = 0; input; output } :: st.rsteps);
        items)
      per_query

and defmacro ctx (sx : Sexp.t) =
  let t = List.hd ctx.tables in
  let self = match sx.node with List (_, _ :: n :: _) -> Option.to_list (Sexp.ident_name n) | _ -> [] in
  let known_globals =
    (* fn/val names and macros of this module and the enclosing ones *)
    ctx.st.known_globals
    @ List.concat_map (fun t -> t.globals @ List.map (fun (m : Macro.t) -> m.name) t.defs) ctx.tables
    @ self
  in
  match Macro.parse ~known_globals ~module_path:ctx.mpath { form = sx; broken = false } with
  | Error ds -> List.iter (emit ctx) ds
  | Ok m ->
      let name_at = match sx.node with List (_, _ :: n :: _) -> n | _ -> sx in
      if List.mem m.name Macro.core_forms then
        report ctx "expand/core-form-shadowed" name_at
          (Printf.sprintf "`%s` is a core form and cannot be defined as a macro" m.name)
      else (
        if List.mem m.name Macro.prelude_macros then
          report ctx "expand/prelude-shadowed" name_at
            (Printf.sprintf "macro `%s` shadows the prelude macro of the same name" m.name);
        match Mmatch.validate_usage m with
        | [] ->
            t.defs <- m :: t.defs;
            (* snapshot for definition-site resolution of the template's macro heads *)
            ctx.st.def_env <- (m, List.map (fun t -> t.defs) ctx.tables) :: ctx.st.def_env
        | ds -> List.iter (emit ctx) ds)

let expand_program ?(limits = default_limits) ?(stubs = false) ?src_tops ~file ~known_globals ~module_name (tops : Sexp.top list) : result =
  let st =
    { limits; known_globals; rdiags = []; rsteps = []; nsteps = 0; next_mark = 1; modules = [];
      exhausted = false; mark_env = Hashtbl.create 16; def_env = []; rmarks = []; stubs; rderived = []; file;
      src_tops = Option.value src_tops ~default:tops; sql_names = [] }
  in
  let table = { defs = []; globals = []; exports = None; sig_form = None } in
  let ctx = { st; tables = [ table ]; mpath = [ module_name ]; frames = [] } in
  let saved = !Derive_util.file_modules in
  Derive_util.file_modules := List.concat_map (fun (tp : Sexp.top) -> Derive_util.declared_modules tp.form) tops;
  Fun.protect ~finally:(fun () -> Derive_util.file_modules := saved) @@ fun () ->
  let _, out =
    List.fold_left_map
      (fun scope (tp : Sexp.top) ->
        if tp.broken then (scope, [ tp ])
        else
          let scope, forms = top ctx scope tp.form in
          (scope, List.map (fun f -> { tp with form = f }) forms))
      [] tops
  in
  let flat = List.concat out in
  let tops = List.mapi (fun i (tp : Sexp.top) -> { tp with form = Sexp.repath [ i ] tp.form }) flat in
  let sources = List.concat (List.mapi (fun i forms -> List.map (fun _ -> i) forms) out) in
  (* a derived form is the top itself or a descendant of it (a module member) *)
  let rec contains (g : Sexp.t) (t : Sexp.t) = t == g || match t.node with List (_, l) -> List.exists (contains g) l | Atom _ -> false in
  let derived =
    List.filter_map
      (fun (g, ty, d) ->
        Option.map (fun j -> (j, ty, d))
          (List.find_index (fun (tp : Sexp.top) -> contains g tp.form) flat))
      (List.rev st.rderived)
  in
  { tops; sources; macros = List.rev table.defs; steps = List.rev st.rsteps; diags = List.rev st.rdiags; marks = st.rmarks;
    all_macros = List.rev_map fst st.def_env; derived; source_forms = List.map (fun (tp : Sexp.top) -> tp.form) flat }
