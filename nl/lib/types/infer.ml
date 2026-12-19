(* Hindley-Milner inference for expressions and patterns (03 §2-§5, 10 §4-§5); top-level
   definitions are checked by [Infer_top], which holds [finalize] and the [Order.plan] loop.

   Levels: a [ctx] at level [l] creates variables at [l]; [let] infers a non-expansive bound
   expression at [l+1] and generalises at [l] (OCaml's value restriction). Top-level annotations
   are resolved at level 1 and generalised at 0; the body of a [fn] is checked against the
   un-generalised annotation, and afterwards every annotation variable must still be a distinct
   unbound variable (the annotation is the contract, 03 §4.3).

   One error per root cause (10 §5): an unbound name is bound to a sentinel variable; every
   unification that involves a sentinel is skipped silently. After any failed unification the
   unbound variables of both sides become sentinels too, so one clash does not cascade.

   Error rows (03 §6.1) are typed as OCaml types polymorphic variants, restricted to the error
   position of [result]. A capitalised name under [Error] that is not a declared constructor is a
   row tag; [(Error (C a))] has the open row [{C}+ρ]; join points unify, so rows grow by union;
   closed rows come only from annotations. Tags are structural and file-global: [state.row_tags]
   fixes each tag's payload at its first use (error/row-payload-mismatch). Where a closed row meets
   a larger closed row in [expect] the expression is wrapped in [Tast.Coerce] (never for function
   values). [let?] shares one error row between its operands, body and result; each closed
   operand records a tentative coercion target, decided by [Infer_top.finalize] at the end of the
   top-level definition, which also closes every row variable left open (11 §1.2: open rows never
   reach emission). Every match is checked by [Exhaust] once its clauses are typed (exhaustiveness,
   redundancy, row subtraction). Modules with signatures, functors and file signatures are checked
   too, and an integer [/] or [mod] becomes a checked [Div] or [Rem] node (the gates of 09 §2). *)

open Ast

(* A resolved signature (see Modules). Its own types are placeholders
   [TCon ({ modpath = ["$sig"]; name }, args)], replaced by the matched module's types. *)
type sigv = {
  svals : (string * Ty.scheme * Loc.span) list;
  swritten : (string * Ast.ty) list;  (* each val as written, refinements intact; a measure as (-> (x : T) S) *)
  stypes : (string * string list * [ `Abstract | `Def of Ast.tydef ] * Ast.tyattrs) list;
      (* name, parameter names as written, definition, declared sendable / private *)
  smacros : string list;
  smeasures : string list;  (* the svals that are abstract measures (06 §7.5) *)
  slemmas : string list;  (* the svals that are bodiless lemmas (06 §5) *)
  sinvs : Tast.sig_item list;  (* typed invariants; logic only, not part of [sorder] *)
  sorder : (string * string) list;  (* (kind: "type" | "val" | "macro", name) in signature order *)
  ssites : (string * (Loc.span * int list)) list;  (* item name -> its span and the path of its form *)
  senv : Env.modenv;  (* the signature's own types, constructors and fields (placeholder paths) *)
  sattrs : (string * Nli.attr list) list;  (* each val's (affine ..) / (borrow ..) attributes *)
}

type functor_def = {
  fn_params : (ident * string option * sigv) list;  (* parameter, signature name if named, signature *)
  fn_sig : (sigitem list * int list) option;  (* result signature and its path, re-resolved per application *)
  fn_body : Ast.top list;
  fn_env : Env.t;  (* definition scope *)
}

type state = {
  file : string;
  src : string;
  module_name : string;
  mutable sentinels : Ty.tv ref list;  (* physical cells *)
  unbound : (string, Ty.t) Hashtbl.t;  (* reported unbound names -> their sentinel *)
  row_tags : (string, Ty.t option) Hashtbl.t;  (* file-level row-tag table *)
  mutable here : Loc.span * int list;  (* node that [resolve_ty] reports at *)
  mutable later : (string, string) Hashtbl.t list;  (* key -> name of the declaring item *)
      (* per enclosing scope, innermost first: "v:x" "t:x" "c:X" "f:x" "m:M" names declared further down (Order) *)
  mutable later_open : (string, unit) Hashtbl.t list;  (* "v:f": f is declared after an (open) that follows the item being checked *)
  mutable anchor : string;  (* the item whose position the definition being checked takes *)
  mutable cmps : (Ty.t * string * Loc.span * int list * (string * string * Loc.span option * string option * string option) list) list;
      (* comparisons whose operand type was unresolved; re-checked at the end of the definition *)
  mutable group : int;  (* next fn group index, unique across the file *)
  mutable produced : string list;
      (* row tags the definition being checked can produce: tag constructions, forwarded rows, and
         the rows of result-typed calls and variables (an over-approximation; error/unused-tag) *)
  mutable sig_rows : sig_row list;  (* closed rows of the current top-level annotation *)
  type_sites : (string, Loc.span * int list) Hashtbl.t;  (* declared type path -> its type form (secondary spans) *)
  sigs : (string, sigv) Hashtbl.t;  (* named signatures by qualified name, file-global *)
  functors : (string, functor_def) Hashtbl.t;  (* functors by qualified name *)
  marks : (int * (string * string list)) list;  (* macro marks (Expand.result.marks) *)
  example_site : int list -> Loc.span -> Loc.span;
  test_names : (string, unit) Hashtbl.t;
  example_uses : (string, int) Hashtbl.t;
  macro_defs : (string list * Macro.t) list;  (* every defmacro, with its module path under the file *)
  mutable join_at : int list option;
      (* the node being checked against a sibling's type at a join with no expectation (an if
         branch, a match arm, a list element) *)
  mutable macro_internal : (string list * string * Ty.scheme) list;
      (* hidden values resolved at a macro's definition module from outside it (Tast.file) *)
  mutable typedefs : Tast.typedef list;  (* the declared types, newest first (Tast.file.typedefs) *)
  mutable gadt_heads : string list;  (* Tast.file.gadt_heads, unsorted *)
  mutable pnames : (Sexp.t * string list) list;
  fn_pnames : (string list, string list) Hashtbl.t;
      (* a top-level fn's parameter names as written, by its [vpath]: the definition side of a
         signature's label mismatch *)
  mutable annots : ((Loc.span * int list) * Ast.ty) list;  (* (: e T) by the node of e: the written T *)
      (* identifiers in refinement predicates and contracts (written as s-expressions) that denote a
         top-level user value: atom span, text, the value's path; resolved where the predicate is written *)
  mutable imports : Tast.import list;  (* the resolved imports, in source order (Tast.file) *)
  mutable nli_refined : Env.refined list;  (* the refined vals of the imported .nli files, in import order (Tast.file) *)
  mutable nli_aliases : (string list * Ast.tydecl) list;  (* the refined aliases of the imported .nli files, in import order (Tast.file) *)
  mutable pskip : string list;  (* names a signature being resolved declares: never recorded *)
  mutable let_gen : (Tast.expr * int list) list;
      (* a generalised let initialiser or letrec member body (the node itself) -> the ids of the type variables
         its binding generalises (Tast.file.let_gen; the send pass makes them rigid there) *)
  mutable in_measure : bool;
      (* a measure body is being checked: there [len], [alen] and [slen] name the prelude length
         functions (06 §3), unless a local binds them *)
  mutable preds : (string list * string * Ty.t) list;
      (* the preds in scope (06 §2.4): module path, name, arrow type. Not values: a name found here is typed only in a predicate (in_pred) *)
  mutable in_pred : bool;  (* inside a requires/ensures/assert/assume predicate: len, alen, slen are in scope (06 §6) *)
  mutable pending : (unit -> unit) list;
      (* exhaustiveness checks of matches whose scrutinee row was open when their clauses were
         typed; run by [finalize] once the definition's rows are closed (newest first) *)
  mutable abs_scope : (string * Ty.t) list;
      (* the locally abstract types of the GADT-matching fn being checked: a body
         annotation naming one of them denotes the constant ([resolve_in], `Local mode) *)
  mutable join_hint : string option;
      (* the hint of a type/mismatch at the join site [join_at]: "annotate the match" for a later arm
         of a GADT match with no expected type *)
  mutable ended_eqs : (Ty.path * Ty.t) list;
      (* the GADT equations of the arms that have ended in the definition being checked: a mismatch
         between such a constant and its former image says the equation ended *)
  mutable defer_tags : (string * Ty.t option * Loc.span * int list) list option;
      (* while a GADT-matching fn's signature is resolved: its row tag uses, registered by Infer_top
         only after the abstract substitution (an escaping payload is never registered) *)
  mutable arm_owner : (Ty.path * string) list;  (* arm-local constant -> the constructor of its arm *)
  mutable payload_escaped : Ty.path list;  (* constants already reported as escaping through a row payload *)
  mutable written_tvs : (Ty.tv ref * string) list;  (* local annotations' variables by written name (diagnostics) *)
  mutable once_types : Ty.path list;
      (* the once types this file declares, its sigs make abstract, its functor parameters
         and imports declare (newest first); non-empty, or a prelude once type, turns on the
         once/in-container checks at written types *)
  mutable affine_names : string list;  (* the (affine ..) names of the fn whose signature is being resolved *)
  mutable uvals : ((Loc.span * int list) * Env.value_info) list;  (* Tast.file.uvals *)
  mutable pat_types : (string * Loc.span * int list * Ty.t) list;  (* Tast.file.pat_types, newest first *)
}

and sig_row = {
  names : string list;
  srow : Ty.row;
  spath : int list;
  who : string;
  kind : string;
  mutable extra : (string * Ty.t option) list;  (* tags the body produces outside the row *)
  mutable first : (Loc.span * int list) option;  (* where the first of them was found *)
}

type ctx = { env : Env.t; level : int; diags : Diag.t list ref; strict : bool; in_fn : string option; st : state }

let make_ctx ?(strict = false) ?(marks = []) ?(macro_defs = []) ?(example_site = fun _ l -> l) ~file ~src ~module_name () =
  let st =
    { file; src; module_name; sentinels = []; unbound = Hashtbl.create 8; row_tags = Hashtbl.create 8;
      here = (Loc.dummy, []); later = []; later_open = []; anchor = ""; cmps = []; group = 0;
      produced = []; sig_rows = []; type_sites = Hashtbl.create 8;
      sigs = Hashtbl.create 4; functors = Hashtbl.create 4; marks; example_site; test_names = Hashtbl.create 8; example_uses = Hashtbl.create 4; macro_defs; join_at = None; macro_internal = []; typedefs = []; gadt_heads = []; pending = []; pnames = []; fn_pnames = Hashtbl.create 16; annots = []; imports = []; nli_refined = []; nli_aliases = []; pskip = []; let_gen = []; in_measure = false; preds = []; in_pred = false; abs_scope = []; join_hint = None; ended_eqs = []; defer_tags = None; arm_owner = []; payload_escaped = []; written_tvs = []; once_types = []; affine_names = []; uvals = []; pat_types = [] }
  in
  { env = Env.empty_module ~parent:None []; level = 0; diags = ref []; strict; in_fn = None; st }

let report ctx d = ctx.diags := d :: !(ctx.diags)
let error_count ctx = List.length (List.filter Diag.is_error !(ctx.diags))
let fresh ctx = Ty.fresh_var ctx.level
let mk (e : Ast.expr) ty desc : Tast.expr = { e = desc; ty; loc = e.loc; path = e.path }
let local_ml (id : ident) = match id.mark with None -> id.name | Some m -> id.name ^ "__" ^ string_of_int m
let qual path name = String.concat "." (path @ [ name ])

(* A callee type's spine: the whole curried chain of its arrow, each component
   with its label, and the result, the first component that is not an arrow. *)
let rec spine (t : Ty.t) : (Ty.lbl * Ty.t) list * Ty.t =
  match Ty.repr t with
  | Ty.TArrow (l, a, r) ->
      let ps, res = spine r in
      ((l, a) :: ps, res)
  | t -> ([], t)

(* the components of two arrows whose labels differ, side by side, each printed
   [~x], [?x] or [x]: a positional component by its own written name ([names1], [names2], aligned
   with the components), else by the other side's label or name, else [_]. *)
let label_lists ?(names1 = []) ?(names2 = []) t1 t2 =
  let name names i = match List.nth_opt names i with Some (Some x) -> Some x | _ -> None in
  let show l names ol onames i =
    match (l : Ty.lbl) with
    | Labelled x -> "~" ^ x
    | Optional x -> "?" ^ x
    | Nolabel -> (
        match name names i with
        | Some x -> x
        | None -> ( match (ol : Ty.lbl) with Labelled x | Optional x -> x | Nolabel -> Option.value (name onames i) ~default:"_"))
  in
  let rec go i a b =
    match (Ty.repr a, Ty.repr b) with
    | Ty.TArrow (l1, _, r1), Ty.TArrow (l2, _, r2) -> (show l1 names1 l2 names2 i, show l2 names2 l1 names1 i) :: go (i + 1) r1 r2
    | _ -> []
  in
  let ps = go 0 t1 t2 in
  let text l = "(" ^ String.concat " " l ^ ")" in
  (text (List.map fst ps), text (List.map snd ps))

(* ---------- sentinels ---------- *)

let sentinel ctx =
  let r = ref (Ty.Unbound (Ty.fresh_id (), ctx.level)) in
  ctx.st.sentinels <- r :: ctx.st.sentinels;
  Ty.TVar r

let is_sentinel_cell ctx r = List.memq r ctx.st.sentinels

let rec has_sentinel ctx t =
  match Ty.repr t with
  | Ty.TVar r -> is_sentinel_cell ctx r
  | TCon (_, a) | TTuple a -> List.exists (has_sentinel ctx) a
  | TArrow (_, a, b) -> has_sentinel ctx a || has_sentinel ctx b
  | TRow r -> List.exists (fun (_, p) -> match p with Some p -> has_sentinel ctx p | None -> false) (Ty.view_row r).tags

(* Every unbound type variable of [t] becomes a sentinel. *)
let rec poison ctx t =
  match Ty.repr t with
  | Ty.TVar ({ contents = Unbound _ } as r) -> if not (is_sentinel_cell ctx r) then ctx.st.sentinels <- r :: ctx.st.sentinels
  | TVar _ -> ()
  | TCon (_, a) | TTuple a -> List.iter (poison ctx) a
  | TArrow (_, a, b) -> poison ctx a; poison ctx b
  | TRow r -> List.iter (fun (_, p) -> Option.iter (poison ctx) p) (Ty.view_row r).tags

type uerr = UMismatch of Ty.t * Ty.t | UOccurs of Ty.t | UPayload of string * Ty.t * Ty.t

let unify_res ctx ~expected ~actual =
  if has_sentinel ctx expected || has_sentinel ctx actual then Ok ()
  else
    let r =
      try Ty.unify expected actual; Ok () with
      | Ty.Mismatch (e, a) -> Error (UMismatch (e, a))
      | Ty.Occurs t -> Error (UOccurs t)
      | Ty.Row_payload_mismatch (n, x, y) -> Error (UPayload (n, x, y))
    in
    (match r with Error _ -> poison ctx expected; poison ctx actual | Ok () -> ());
    r

(* Would [a] and [b] unify? Decided on copies, so nothing is bound. *)
let unifiable a b =
  match Ty.instantiate 0 (Ty.generalize (-1) (Ty.TTuple [ a; b ])) with
  | Ty.TTuple [ a; b ] -> ( try Ty.unify a b; true with _ -> false)
  | _ -> false

(* ---------- diagnostics helpers ---------- *)

let env_excerpt ctx =
  let seen = ref [] in
  List.filter_map
    (fun (n, t) ->
      if List.mem n !seen then None
      else (
        seen := n :: !seen;
        Some (n, Ty.to_string t, None, None, None)))
    (Env.local_types ctx.env)
  |> List.filteri (fun i _ -> i < 8)

let node_text ctx (loc : Loc.span) =
  let n = String.length ctx.st.src in
  if loc.file = ctx.st.file && 0 <= loc.start.off && loc.start.off < loc.stop.off && loc.stop.off <= n then
    Some (String.sub ctx.st.src loc.start.off (loc.stop.off - loc.start.off))
  else None

let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] }

(* A parameter's arrow label and the type its body sees: [(?x : T)] is a
   [?x] component of payload type [T] and binds [x : (option T)]; a defaulted [(?x : T = d)] binds [T]. *)
let ty_lbl : Ast.plabel -> Ty.lbl = function PNone -> Nolabel | PLabelled x -> Labelled x | POptional (x, _) -> Optional x
let body_ty (l : Ast.plabel) t = match l with POptional (_, None) -> Ty.option_ t | _ -> t

(* type/optional-unerasable: an optional parameter with no positional parameter after it (the
   anonymous [()] counts) can never be omitted; the first such parameter is reported. *)
let unerasable ctx ~loc ~path (pls : Ast.plabel list) =
  let rec go = function
    | [] -> ()
    | Ast.POptional (x, _) :: rest when not (List.exists (fun l -> l = Ast.PNone) rest) ->
        report ctx
          (Diag.make ~code:"type/optional-unerasable" ~span:loc ~path
             ~fixes:[ hint "add a positional parameter after the optional one, usually `()`" ]
             (Printf.sprintf "optional parameter `?%s` can never be omitted: add a positional parameter after it, usually `()`" x))
    | _ :: rest -> go rest
  in
  go pls

let replace_fix ctx ~applicability ~path title text =
  { Diag.title; applicability; kind = None; cls = Local; edits = [ Replace { file = ctx.st.file; path; replace = text } ] }

let later_owner ctx kind name = List.find_map (fun t -> Hashtbl.find_opt t (kind ^ ":" ^ name)) ctx.st.later
let declared_later ctx kind name = later_owner ctx kind name <> None

(* Reported once per (declaring item, anchor): A and B of one later type are one root cause. *)
let later_diag ctx ~loc ~path ~kind ~key name =
  let owner = Option.value (later_owner ctx kind key) ~default:name in
  let dkey = Printf.sprintf "later:%s@%s" owner ctx.st.anchor in
  if not (Hashtbl.mem ctx.st.unbound dkey) then (
  Hashtbl.replace ctx.st.unbound dkey Ty.unit_;
  if kind = "v" && List.exists (fun t -> Hashtbl.mem t (kind ^ ":" ^ key)) ctx.st.later_open then
    report ctx
      (Diag.make ~code:"type/unbound" ~span:loc ~path
         ~fixes:[ hint (Printf.sprintf "move the (open) above %s, or define %s before it" ctx.st.anchor name) ]
         (Printf.sprintf "`%s` is declared after an (open) that follows this use; move the open above `%s` or define `%s` before it"
            name ctx.st.anchor name))
  else
  report ctx
    (Diag.make ~code:"type/unbound" ~span:loc ~path
       ~fixes:[ hint (Printf.sprintf "move the definition of %s above %s" name ctx.st.anchor) ]
       (Printf.sprintf "`%s` is declared later in this file; move its definition above `%s`" name ctx.st.anchor)))

let edit_distance a b =
  let la = String.length a and lb = String.length b in
  let d = Array.make_matrix (la + 1) (lb + 1) 0 in
  for i = 0 to la do d.(i).(0) <- i done;
  for j = 0 to lb do d.(0).(j) <- j done;
  for i = 1 to la do
    for j = 1 to lb do
      let c = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      d.(i).(j) <- min (min (d.(i - 1).(j) + 1) (d.(i).(j - 1) + 1)) (d.(i - 1).(j - 1) + c)
    done
  done;
  d.(la).(lb)

(* Nearest candidate by edit distance <= 2 (and < the name's length, so one-letter names get no
   suggestion); [prefix] also accepts a candidate of 3+ chars that is a prefix of the name. *)
let nearest ?(prefix = false) name cands =
  let scored =
    List.filter_map
      (fun c ->
        if c = name then None
        else
          let d = edit_distance name c in
          if d <= 2 && d < String.length name then Some (d, c)
          else if prefix && String.length c >= 3 && String.length c < String.length name
                  && String.sub name 0 (String.length c) = c then Some (3, c)
          else None)
      (List.sort_uniq compare cands)
  in
  match List.sort compare scored with (_, c) :: _ -> Some c | [] -> None

let keys tbl = Hashtbl.fold (fun k _ acc -> k :: acc) tbl []

(* A mismatch between a locally abstract constant no longer under an equation and the image an
   ended arm gave it: the note " (the equation a = int ends with its arm)". *)
let ended_equation ctx x y =
  if ctx.st.ended_eqs = [] then None
  else
    let side c other =
      match Ty.repr c with
      | Ty.TCon (p, []) when Ty.is_abstract p && not (List.mem_assoc p !Ty.equations) ->
          List.find_map
            (fun (q, t) ->
              if q <> p then None
              else
                match Ty.to_strings [ c; t; other ] with
                | [ cs; ts; os ] when ts = os -> Some (Printf.sprintf " (the equation %s = %s ends with its arm)" cs ts)
                | _ -> None)
            ctx.st.ended_eqs
      | _ -> None
    in
    match side x y with Some n -> Some n | None -> side y x

(* the hint for a type/mismatch between two time types, or float against
   Instant.t/Duration.t, keyed on the heads; [None] for any other pair *)
let time_hint (expected : Ty.t) (found : Ty.t) : string option =
  let head t =
    match Ty.repr t with
    | Ty.TCon ({ modpath = [ (("Instant" | "Duration" | "Date" | "Datetime" | "Tz") as m) ]; name = "t" }, args) -> Some (m, args)
    | Ty.TCon ({ modpath = []; name = "float" }, []) -> Some ("float", [])
    | _ -> None
  in
  let utc z = match Ty.repr z with Ty.TCon ({ modpath = [ "Tz" ]; name = "utc" }, []) -> true | _ -> false in
  match (head expected, head found) with
  | Some ("Tz", [ _ ]), Some ("Tz", [ _ ]) ->
      (* a zone is not a view; its kind is fixed where it is made *)
      Some
        "a zone has a kind: `Tz.utc-zone` is utc, a loaded or POSIX zone is zoned, `Stdenv.local-zone?` is local; take the kind the function needs"
  | Some ("Datetime", [ z ]), Some ("Datetime", [ _ ]) ->
      Some
        (Printf.sprintf "`%s` is not `%s`: a datetime is a view in one zone; convert the instant, `(Datetime.%s (Datetime.instant d))`"
           (Ty.to_string found) (Ty.to_string expected) (if utc z then "in-utc" else "in-zone tz"))
  | Some ("Instant", _), Some ("Duration", _) | Some ("Duration", _), Some ("Instant", _) ->
      Some "`Instant.t` is a point and `Duration.t` a length: `Instant.add` a point and a length; `Instant.diff` two points"
  | Some ("Date", _), Some ("Instant", _) | Some ("Instant", _), Some ("Date", _) ->
      Some "`Date.t` has no zone; from an instant, `(Datetime.date (Datetime.in-zone tz i))`; back, `(Datetime.start-of-day tz d)`"
  | Some ("float", _), Some (("Instant" | "Duration"), _) | Some (("Instant" | "Duration"), _), Some ("float", _) ->
      Some "`Eio.Time.now` is float seconds; `Eio.Clock.now` gives an `Instant.t` (`Instant.of-float-seconds?` bridges)"
  | _ -> None

(* the hint for a type/mismatch between the Sql kinds, keyed on the heads; [None] for any other pair.
   Tried after [time_hint], on the outer pair, then the innermost differing one. The Mssql handles get
   the twin hints (their kinds are Sql's) *)
let sql_hint (expected : Ty.t) (found : Ty.t) : string option =
  let head_in m t = match Ty.repr t with Ty.TCon ({ modpath = [ m' ]; name }, args) when m' = m -> Some (name, args) | _ -> None in
  let kind t = match head_in "Sql" t with Some ((("ro" | "rw" | "read") as k), []) -> Some k | Some ("write", [ _ ]) -> Some "write" | _ -> None in
  let is_string t = match Ty.repr t with Ty.TCon ({ modpath = []; name = "string" }, []) -> true | _ -> false in
  let hint m =
    let head = head_in m in
    let modes = function
      | (Some "read", Some "write") | (Some "write", Some "read") ->
          Some (Printf.sprintf "`%s.fetch` runs read queries and `%s.exec` write queries: match the constructor to the call" m m)
      | (Some "write", Some "write") -> Some "two write queries with different conflict types: match each with its own `Conflict` arm"
      | _ -> None
    in
    match (head expected, head found) with
    | Some ((("conn" | "pool") as a), [ k ]), Some (b, [ k' ]) when a = b -> (
        match (kind k, kind k') with
        | Some "rw", Some "ro" | Some "ro", Some "rw" ->
            Some (Printf.sprintf "writes need a read-write connection: `%s.connect` or `%s.pool`; `connect-read-only` only reads" m m)
        | _ -> None)
    | Some ("query", [ _; _; m1 ]), Some ("query", [ _; _; m2 ]) when Ty.to_string m1 <> Ty.to_string m2 -> modes (kind m1, kind m2)
    | Some ("write", [ _ ]), Some ("write", [ _ ]) | Some ("read", []), Some ("write", [ _ ]) | Some ("write", [ _ ]), Some ("read", []) ->
        modes (kind expected, kind found)
    | Some ("query", _), None when is_string found ->
        Some (Printf.sprintf "a query is built from a string literal by `%s.read-query`/`write-query`, never passed as text" m)
    | None, Some ("query", _) when is_string expected ->
        Some (Printf.sprintf "a query is built from a string literal by `%s.read-query`/`write-query`, never passed as text" m)
    | _ -> None
  in
  match hint "Sql" with Some h -> Some h | None -> hint "Mssql"

(* Url.t, Html.t, string and Req.text are distinct nominal types; the pairs that are mistaken for each other *)
let ui_hint (expected : Ty.t) (found : Ty.t) : string option =
  let name t = match Ty.repr t with Ty.TCon (p, []) -> Some (p.modpath, p.name) | _ -> None in
  match (name expected, name found) with
  | Some ([ "Url" ], "t"), Some ([], "string") -> Some "a URL comes from `Url.of-string?` (a literal) or `Url.of-req?` (request text), never a plain string"
  | Some ([ "Html" ], "t"), Some ([], "string") -> Some "`Ui.text` for text; `Html.of-req` escapes; `Html.raw` is counted"
  | Some ([], "string"), Some ([ "Req" ], "text") ->
      Some "`Ui.text-req`/`Ui.value-req` take request text; elsewhere check it (`Req.one-of?`, `Req.to-int?`)"
  (* a JSON fragment is minted only by the writers, so text is never spliced in as structure *)
  | Some ([ "Req" ], "json-out"), Some ([ "Req" ], "text") ->
      Some "a JSON fragment comes only from the `Req.json-*` writers; quote request text with `Req.json-text`"
  | Some ([ "Req" ], "text"), Some ([ "Req" ], "json-out") -> Some "a JSON fragment leaves as request text through `Req.json-out-text`"
  | _ -> None

let kind_hint e a =
  match time_hint e a with Some h -> Some h | None -> ( match sql_hint e a with Some h -> Some h | None -> ui_hint e a)

let mismatch_diag ctx ~loc ~path ?(fixes = []) ~expected ~actual err =
  let env = env_excerpt ctx in
  match err with
  | UOccurs t ->
      Diag.make ~code:"type/occurs" ~span:loc ~path ~env
        ~fixes:[ hint "annotate the expression or a parameter to break the cycle" ]
        (Printf.sprintf "infinite type: %s would contain itself" (Ty.to_string t))
  | UPayload (n, x, y) ->
      Diag.make ~code:"error/row-payload-mismatch" ~span:loc ~path ~env ~expected:(Ty.to_string x) ~actual:(Ty.to_string y)
        ~fixes:[ hint (Printf.sprintf "use one payload type for %s" n) ]
        (Printf.sprintf "error tag %s carries %s and %s" n (Ty.to_string x) (Ty.to_string y))
  | UMismatch (ie, ia) ->
      let es = Ty.to_string expected and acs = Ty.to_string actual in
      let ies = Ty.to_string ie and ias = Ty.to_string ia in
      let msg =
        if ies = es then Printf.sprintf "expected %s, found %s" es ias
        else Printf.sprintf "expected %s, found %s in %s" ies ias es
      in
      let msg =
        match ended_equation ctx ie ia with
        | Some note when String.length msg + String.length note <= 160 -> msg ^ note
        | _ -> msg
      in
      let fixes =
        if fixes <> [] then fixes
        else
          match (match kind_hint expected actual with Some h -> Some h | None -> kind_hint ie ia) with
          | Some h -> [ { (hint h) with kind = Some "rewrite_hint" } ]
          | None -> [ hint ("annotate or change the expression to " ^ es) ]
      in
      Diag.make ~code:"type/mismatch" ~span:loc ~path ~env ~expected:es ~actual:acs ~fixes msg

(* ---------- error rows ---------- *)

let is_result_path (p : Ty.path) = p.modpath = [] && p.name = "result"

(* [(result T (TRow r))] -> [Some (T, r)] *)
let result_row t =
  match Ty.repr t with
  | Ty.TCon (p, [ a; e ]) when is_result_path p -> ( match Ty.repr e with TRow r -> Some (a, r) | _ -> None)
  | _ -> None

(* The row of a row type or of a result's error position. *)
let err_row t = match Ty.repr t with Ty.TRow r -> Some r | _ -> Option.map snd (result_row t)

(* Canonical resolution where possible; the pure view when canonicalising would raise. *)
let resolved_row r = try Ty.repr_row r with _ -> Ty.view_row r
let row_closed r = match (Ty.view_row r).rest with Ty.Closed -> true | RVar _ -> false
let tag_names r = List.sort_uniq compare (List.map fst (resolved_row r).tags)
let closed_row tags = Ty.TRow { tags = Ty.sort_tags tags; rest = Closed }

(* Some row in [t] is still an unresolved row variable. *)
let rec has_open_row t =
  match Ty.repr t with
  | Ty.TVar _ -> false
  | TCon (_, a) | TTuple a -> List.exists has_open_row a
  | TArrow (_, a, b) -> has_open_row a || has_open_row b
  | TRow r -> (
      let v = Ty.view_row r in
      List.exists (fun (_, p) -> match p with Some p -> has_open_row p | None -> false) v.tags
      || match v.rest with RVar { contents = RUnbound _ } -> true | _ -> false)

(* A closed expected row met by an open actual row with tags outside it, where the expected row
   is the current top-level annotation's (recognised by its tag set): the body produces a tag the
   signature does not list. The extra tags are collected on the signature row and reported once
   per definition by [flush_row_open] (one root cause, 10 §5); [true] when recorded. *)
let row_open_note ctx ~loc ~path ~expected ~actual =
  match (err_row expected, err_row actual) with
  | Some er, Some ar when row_closed er && not (row_closed ar) -> (
      let er = resolved_row er and ar = resolved_row ar in
      let extra = List.filter (fun (n, _) -> not (List.mem_assoc n er.tags)) ar.tags in
      let names = List.sort_uniq compare (List.map fst er.tags) in
      match List.find_opt (fun s -> s.names = names) ctx.st.sig_rows with
      | Some s when extra <> [] ->
          List.iter (fun (n, p) -> if not (List.mem_assoc n s.extra) then s.extra <- s.extra @ [ (n, p) ]) extra;
          if s.first = None then s.first <- Some (loc, path);
          true
      | _ -> false)
  | _ -> false

(* error/row-open-in-sig for a definition: at the first offending expression, with the machine-
   applicable fix replacing the annotation's row by the full inferred closed row. *)
let flush_row_open ctx s =
  match s.first with
  | Some (loc, path) when s.extra <> [] ->
      let tags = (resolved_row s.srow).tags in
      let declared = Ty.to_string (closed_row tags) and union = Ty.to_string (closed_row (tags @ s.extra)) in
      report ctx
        (Diag.make ~code:"error/row-open-in-sig" ~span:loc ~path ~expected:declared ~actual:union
           ~fixes:[ replace_fix ctx ~applicability:Machine ~path:s.spath ("declare the row " ^ union) union ]
           (Printf.sprintf "%s %s returns %s but its body can produce %s" s.kind s.who declared union))
  | _ -> ()

(* The diagnostic for a failed unification, or [None] when it was recorded as row-open-in-sig. *)
let unify_failure ctx ~loc ~path ?fixes ~expected ~actual err =
  if row_open_note ctx ~loc ~path ~expected ~actual then None
  else Some (mismatch_diag ctx ~loc ~path ?fixes ~expected ~actual err)

(* A name used as a row tag that is also a constructor of a declared variant (or [Some]/[None]/
   [Ok]/[Error]) in scope or further down the file: error/ctor-clash, once per tag. *)
let is_declared_ctor ctx c = Env.lookup_ctor ctx.env [] c <> None || declared_later ctx "c" c

let ctor_clash ctx ~loc ~path c =
  let key = "clash:" ^ c in
  if not (Hashtbl.mem ctx.st.unbound key) then (
    Hashtbl.replace ctx.st.unbound key Ty.unit_;
    let ty = match Env.lookup_ctor ctx.env [] c with Some ci -> " of type " ^ ci.cty | None -> "" in
    report ctx
      (Diag.make ~code:"error/ctor-clash" ~span:loc ~path
         ~fixes:[ hint (Printf.sprintf "rename the row tag %s or the constructor %s" c c) ]
         (Printf.sprintf "%s is a declared constructor%s and is also used as an error-row tag" c ty)))

let payload_str = function None -> "no payload" | Some t -> Ty.to_string t

(* Syntactic equality (links followed, cells by identity, no equation expanded; rows never equal):
   the or-pattern equation intersection. *)
let rec syn_eq a b =
  match (Ty.repr a, Ty.repr b) with
  | Ty.TVar r, Ty.TVar s -> r == s
  | TCon (p, xs), TCon (q, ys) -> p = q && syn_eqs xs ys
  | TTuple xs, TTuple ys -> syn_eqs xs ys
  | TArrow (_, a, r), TArrow (_, b, s) -> syn_eq a b && syn_eq r s
  | _ -> false
and syn_eqs xs ys = List.length xs = List.length ys && List.for_all2 syn_eq xs ys

(* A row tag payload is file-wide (03 §6.1): it must not mention a locally abstract or arm-local
   constant. type/escape, once per (tag, definition); an arm-local constant (named first
   when the payload has both) is named with its arm. True when the payload escapes: [tag_use] then
   never registers it, so the tag's file-wide payload is fixed by its first non-escaping use. *)
let payload_escape ctx ~loc ~path c (p : Ty.t option) =
  let rec all acc t =
    match Ty.repr t with
    | Ty.TCon (q, []) when Ty.is_abstract q -> if List.mem q acc then acc else acc @ [ q ]
    | TVar _ -> acc
    | TCon (_, a) | TTuple a -> List.fold_left all acc a
    | TArrow (_, a, b) -> all (all acc a) b
    | TRow r -> List.fold_left (fun acc (_, p) -> match p with Some p -> all acc p | None -> acc) acc (Ty.view_row r).tags
  in
  match Option.fold ~none:[] ~some:(all []) p with
  | [] -> false
  | found ->
      let a = match List.find_opt (fun q -> List.mem_assoc q ctx.st.arm_owner) found with Some q -> q | None -> List.hd found in
      let key = Printf.sprintf "escape:%s@%s" c ctx.st.anchor in
      if not (Hashtbl.mem ctx.st.unbound key) then (
        Hashtbl.replace ctx.st.unbound key Ty.unit_;
        ctx.st.payload_escaped <- a :: ctx.st.payload_escaped;
        let an = Ty.path_to_string a in
        let what =
          match List.assoc_opt a ctx.st.arm_owner with
          | Some owner -> Printf.sprintf "which exists only inside the `%s` arm" owner
          | None ->
              Printf.sprintf "a locally abstract type of %s"
                (match ctx.in_fn with Some f -> Printf.sprintf "`%s`" f | None -> "this definition")
        in
        report ctx
          (Diag.make ~code:"type/escape" ~span:loc ~path
             ~fixes:[ hint (Printf.sprintf "give the payload of %s a type that does not mention `%s`" c an) ]
             (Printf.sprintf "error tag `%s`'s payload mentions `%s`, %s; row payloads are file-wide" c an what)));
      true

(* [payload_escape] for every row tag of [t] (a GADT-matching fn's signature, whose annotation
   variables are constants in the body: Infer_top). *)
let rec row_payload_escapes ctx ~loc ~path t =
  match Ty.repr t with
  | Ty.TVar _ -> ()
  | TCon (_, a) | TTuple a -> List.iter (row_payload_escapes ctx ~loc ~path) a
  | TArrow (_, a, b) -> row_payload_escapes ctx ~loc ~path a; row_payload_escapes ctx ~loc ~path b
  | TRow r -> List.iter (fun (c, p) -> ignore (payload_escape ctx ~loc ~path c p)) (Ty.view_row r).tags

(* A use of row tag [c] with payload [p]: the first use in the file fixes the payload; a later use
   is unified with an instance of it (a payload that mentions type variables stays polymorphic).
   Reported once per (tag, definition). A payload that escapes is not registered. *)
let tag_use ctx ~loc ~path c (p : Ty.t option) =
  match ctx.st.defer_tags with
  | Some l -> ctx.st.defer_tags <- Some (l @ [ (c, p, loc, path) ])
  | None ->
  if not (payload_escape ctx ~loc ~path c p) then
  match Hashtbl.find_opt ctx.st.row_tags c with
  | None ->
      Hashtbl.replace ctx.st.row_tags c p
  | Some q ->
      let sent = function Some t -> has_sentinel ctx t | None -> false in
      let ok =
        sent p || sent q
        ||
        match (p, q) with
        | None, None -> true
        | Some p, Some q ->
            (* decided on copies first, so a clash leaves no partial bindings *)
            let inst = Ty.instantiate ctx.level (Ty.generalize 0 q) in
            unifiable inst p && (match unify_res ctx ~expected:inst ~actual:p with Ok () -> true | Error _ -> false)
        | _ -> false
      in
      let key = Printf.sprintf "payload:%s@%s" c ctx.st.anchor in
      if (not ok) && not (Hashtbl.mem ctx.st.unbound key) then (
        Hashtbl.replace ctx.st.unbound key Ty.unit_;
        report ctx
          (Diag.make ~code:"error/row-payload-mismatch" ~span:loc ~path ~expected:(payload_str q) ~actual:(payload_str p)
             ~fixes:[ hint (Printf.sprintf "use one payload type for %s: row tags are structural, one payload per file" c) ]
             (Printf.sprintf "error tag %s carries %s here but %s at its first use" c (payload_str p) (payload_str q))))

(* The definition being checked can produce the tags of [t]'s error row (see [finish]). *)
let note_produced ctx t =
  match err_row t with Some r -> ctx.st.produced <- tag_names r @ ctx.st.produced | None -> ()

(* Closed-row subsumption (03 §6.1): [te : (result T' Ra)] where [(result T Rc)] is expected,
   both rows closed and [Ra] a strict subset of [Rc] -> [Coerce (te, Rc)]. Only a result value
   is widened, never a function value. *)
let try_widen ctx (te : Tast.expr) ~expected : Tast.expr option =
  match (result_row expected, result_row te.ty) with
  | Some (t, rc), Some (t', ra)
    when row_closed rc && row_closed ra && tag_names rc <> tag_names ra
         && (try Ty.subsumes_row ~sub:ra ~sup:rc with _ -> false)
         && unifiable t t' -> (
      match unify_res ctx ~expected:t ~actual:t' with
      | Ok () -> Some { te with e = Coerce (te, rc); ty = expected }
      | Error _ -> None)
  | _ -> None

(* Unify at a node; report on failure (no wrap fixes). *)
let unify_at ctx ~loc ~path ~expected ~actual =
  match unify_res ctx ~expected ~actual with
  | Ok () -> true
  | Error err ->
      Option.iter (report ctx) (unify_failure ctx ~loc ~path ~expected ~actual err);
      false

(* a function value whose arrow differs from the expected one in labels only
   (after a failed unification, which binds nothing a label-free unification would not) is
   type/mismatch naming both sides' labels. *)
let label_mismatch ~loc ~path ~expected (te : Tast.expr) =
  if not (Ty.labels_differ_only expected te.ty) then None
  else
    let here, want = label_lists te.ty expected in
    if here = want then None
    else
      let who =
        match te.e with
        | Var { ml; path = p; _ } ->
            (* an imported value's [ml] is already qualified ([L.m]) *)
            let n = if p <> [] && String.starts_with ~prefix:(String.concat "." p ^ ".") ml then ml else String.concat "." (p @ [ ml ]) in
            Printf.sprintf "`%s`" (fst (Mlname.split_mark n))
        | _ -> "this function"
      in
      Some
        (Diag.make ~code:"type/mismatch" ~span:loc ~path ~expected:(Ty.to_string expected) ~actual:(Ty.to_string te.ty)
           ~fixes:[ hint "wrap it in a `lambda` that passes the arguments with the expected labels" ]
           (Printf.sprintf "%s has labels %s here and %s are expected; wrap it in a `lambda` or write the same labels" who here want))

(* The node [te] of source [e] must have type [expected]. *)
let expect ctx (e : Ast.expr) (te : Tast.expr) expected : Tast.expr =
  match try_widen ctx te ~expected with
  | Some w -> w
  | None ->
  match unify_res ctx ~expected ~actual:te.ty with
  | Ok () -> te
  | Error err ->
      let wrap =
        match (err, Ty.expand expected) with
        | UMismatch _, TCon ({ modpath = []; name = "option" }, [ t ]) when unifiable t te.ty -> Some "Some"
        | UMismatch _, TCon ({ modpath = []; name = "result" }, [ t; _ ]) when unifiable t te.ty -> Some "Ok"
        | _ -> None
      in
      (* two different closed rows joined with no expectation: the binding needs the union *)
      let union =
        match (ctx.st.join_at, result_row expected, result_row te.ty) with
        | Some p, Some (t, rc), Some (t', ra)
          when p = e.path && row_closed rc && row_closed ra && tag_names rc <> tag_names ra && unifiable t t' ->
            let tags = (resolved_row rc).tags in
            let tags = tags @ List.filter (fun (n, _) -> not (List.mem_assoc n tags)) (resolved_row ra).tags in
            Some (Ty.to_string (Ty.result_ t (closed_row tags)))
        | _ -> None
      in
      let join_hint = match (ctx.st.join_hint, ctx.st.join_at) with Some h, Some p when p = e.path -> Some h | _ -> None in
      let fixes =
        match (wrap, node_text ctx e.loc, union) with
        | _, _, _ when join_hint <> None -> [ hint (Option.get join_hint) ]
        | _, _, Some u -> [ hint ("annotate the binding with the union row " ^ u) ]
        | Some c, Some txt, None ->
            [ replace_fix ctx ~applicability:Machine ~path:e.path ("wrap in " ^ c) (Printf.sprintf "(%s %s)" c txt) ]
        | _ -> []
      in
      (match label_mismatch ~loc:e.loc ~path:e.path ~expected te with
      | Some d -> report ctx d
      | None -> Option.iter (report ctx) (unify_failure ctx ~loc:e.loc ~path:e.path ~fixes ~expected ~actual:te.ty err));
      { te with ty = expected }

(* ---------- types ---------- *)

let subst = Ty.subst

let type_names ctx = List.concat_map (fun (m : Env.modenv) -> keys m.types) (Env.all_scopes ctx.env)

(* Replace whole-token occurrences of [a] by [b] in [s] (for type-name fixes). *)
let replace_token s a b =
  let is_id c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '?' | '!' | '\'' | '.' -> true | _ -> false in
  let la = String.length a and n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    if !i + la <= n && String.sub s !i la = a && (!i = 0 || not (is_id s.[!i - 1]))
       && (!i + la = n || not (is_id s.[!i + la])) then (
      Buffer.add_string buf b;
      i := !i + la)
    else (
      Buffer.add_char buf s.[!i];
      incr i)
  done;
  Buffer.contents buf

let unknown_type ?fallback ctx ~loc ~path name msg =
  let fallback =
    match fallback with Some f -> f | None -> Printf.sprintf "declare type %s, or use a single-letter type variable" name
  in
  let fixes =
    match (nearest ~prefix:true name (type_names ctx), node_text ctx loc) with
    | Some c, Some txt when String.length name > 1 ->
        [ replace_fix ctx ~applicability:Maybe ~path (Printf.sprintf "use type %s" c) (replace_token txt name c) ]
    | _ -> [ hint fallback ]
  in
  report ctx (Diag.make ~code:"type/unknown" ~span:loc ~path ~fixes msg);
  sentinel ctx

let apply_decl ctx ~loc ~path name (d : Env.tydecl) args =
  let n = List.length d.tparams and k = List.length args in
  if n <> k then (
    report ctx
      (Diag.make ~code:"type/arity" ~span:loc ~path
         ~fixes:[ hint (Printf.sprintf "give %s exactly %d type argument%s" name n (if n = 1 then "" else "s")) ]
         (Printf.sprintf "type %s takes %d argument%s, %d given" name n (if n = 1 then "" else "s") k));
    sentinel ctx)
  else match d.tdef with `Alias body -> subst (List.combine d.tparams args) body | _ -> Ty.TCon (d.tpath, args)

(* [mode]: `Quant -- implicit single-letter variables at level+1 (top-level annotations, generalised
   by the caller); `Local -- single letters are unification variables at the current level; `Decl --
   only the variables already in [tbl] (a type declaration's head); `Gctor -- as `Decl, but a single
   letter not in [tbl] is a fresh level-1 variable added to it (a GADT constructor's own variable). *)
(* A qualified reference whose head names a module still being defined ([Env.module_path]: the
   file's open modules, outermost first) is rejected here: OCaml binds [M] only after its
   [struct ... end] closes (03 §4.5). Reports and answers true. *)
let self_qualified ctx ~loc ~path qpath name =
  match qpath with
  | m :: rest when List.mem m (Env.module_path ctx.env) ->
      report ctx
        (Diag.make ~code:"type/unbound" ~span:loc ~path
           ~fixes:[ hint (Printf.sprintf "write %s" (qual rest name)) ]
           (Printf.sprintf "`%s` is not in scope inside its own body; write `%s`" m (qual rest name)));
      true
  | _ -> false

(* Module hygiene (08 §2.3 rule 3): a template's free value reference, marked [m], with no binder
   of that mark, resolves by binding identity from the module [P] that defines the macro
   ([Env.lookup_defsite]: [P]'s values exported or hidden, then enclosing modules, then the
   prelude), when the use site is outside [P] and [P] is not an enclosing module (whose names the
   use site sees anyway). It never falls back to the use site's scope: [`Unbound] when [P] sees no
   such name. The reference is spelled relative to the common enclosing module; a hidden value is
   recorded for the emitted signature (11 addenda) unless [internal] is false (a predicate name,
   which emits nothing). *)
let defsite ?(internal = true) ctx (id : Ast.ident) path =
  let rec is_prefix p q = match (p, q) with [], _ -> true | x :: p', y :: q' -> x = y && is_prefix p' q' | _ -> false in
  let rec strip p q = match (p, q) with x :: p', y :: q' when x = y -> strip p' q' | _ -> p in
  match (path, Option.bind id.mark (fun m -> List.assoc_opt m ctx.st.marks)) with
  | [], Some (_, defmod) when not (Env.is_local ctx.env id) ->
      let cur = Env.module_path ctx.env in
      if is_prefix defmod cur then `Use_site
      else (
        match Env.lookup_defsite ctx.env defmod id.name with
        | Some (vi, hidden, where) ->
            let where = Option.value where ~default:[] in
            if hidden && internal then ctx.st.macro_internal <- (where, id.name, vi.scheme) :: ctx.st.macro_internal;
            `Found (vi, strip where cur)
        | None -> `Unbound)
  | _ -> `Use_site

(* Record what the identifiers of a refinement predicate or contract denote here, by the rule a
   program name follows ([defsite] for a macro template's name, else positional lookup, opens
   included). The refinement checker reads [Tast.file.pnames] and never re-resolves a name. Only top-level
   user values are recorded, against the atom node itself: the copies an expansion makes of one
   atom (a template's, or a macro argument placed twice) are distinct nodes, though they may share
   span, mark and path. *)
let record_pred ctx (s : Sexp.t) =
  let rec walk ?(bound = []) (s : Sexp.t) =
    match s.node with
    (* a quantifier (06 §2.3, by shape): its head is no value, its binder shadows in its body *)
    | List
        ( Paren,
          [ { node = Atom (Ident, ("forall" | "exists" | "sum")); _ };
            { node = List (Paren, [ { node = List (Paren, [ { node = Atom (Ident, x); _ }; { node = Atom (Ident, ":"); _ }; _ ]); _ } ]); _ };
            l;
            b ] ) ->
        walk ~bound l;
        walk ~bound:(x :: bound) b
    | Atom (Ident, x) when List.mem x bound -> ()
    | Atom (Ident, x) when not (List.mem x ctx.st.pskip) -> (
        let parts = String.split_on_char '.' x in
        match List.rev parts with
        | name :: rpath when name <> "" && List.for_all (fun p -> p <> "") rpath -> (
            let id = { name; mark = s.mark; loc = s.span; ipath = s.path } in
            let found =
              match defsite ~internal:false ctx id (List.rev rpath) with
              | `Found (vi, _) -> Some vi
              | `Unbound -> None
              | `Use_site -> Env.lookup_value ctx.env id (List.rev rpath)
            in
            match found with
            | Some vi when Env.user_vpath vi <> [] && not (rpath = [] && Env.is_local ctx.env id) ->
                ctx.st.pnames <- (s, vi.vpath) :: ctx.st.pnames
            | _ -> ())
        | _ -> ())
    | Atom _ -> ()
    | List (_, xs) -> List.iter (walk ~bound) xs
  in
  walk s

(* The module that declares the type at [p], with its declaration. *)
let type_home ctx (p : Ty.path) =
  let find (m : Env.modenv) = Option.map (fun d -> (m, d)) (Hashtbl.find_opt m.types p.name) in
  match p.modpath with
  | [] -> List.find_map find (Env.all_scopes ctx.env)
  | mp -> Option.bind (Env.lookup_module ctx.env mp) find

(* The outermost GADT under which the type variable [id] occurs in an (expanded) alias body, if
   any: a refinement written for that parameter would sit in a GADT index (06 §7.2). *)
let gadt_index_of ctx id body =
  let rec go under t =
    match Ty.repr t with
    | Ty.TVar r -> ( match !r with Ty.Unbound (j, _) when j = id -> under | _ -> None)
    | TCon (p, args) ->
        let under =
          match under with
          | Some _ -> under
          | None -> (
              match type_home ctx p with Some (_, { tdef = `Gadt _; _ }) -> Some (Ty.path_to_string p) | _ -> None)
        in
        List.find_map (go under) args
    | TTuple ts -> List.find_map (go under) ts
    | TArrow (_, a, b) -> List.find_map (go under) [ a; b ]
    | TRow r -> List.find_map (fun (_, p) -> Option.bind p (go under)) (Ty.view_row r).tags
  in
  go None body

(* The outermost refinement written inside a type, in reading order (GADT indices). *)
let rec first_refine (t : Ast.ty) : Ast.ty option =
  match t with
  | TRefine _ -> Some t
  | TVar _ -> None
  | TName (_, _, a) | TTuple a -> List.find_map first_refine a
  | TArrow (a, r) -> (match List.find_map (fun (_, t) -> first_refine t) a with Some _ as x -> x | None -> first_refine r)
  | TSendable b -> first_refine b
  | TResult (t, RowType e) -> (match first_refine t with Some _ as x -> x | None -> first_refine e)
  | TResult (t, Row r) -> (
      match first_refine t with Some _ as x -> x | None -> List.find_map (fun (_, ts) -> List.find_map first_refine ts) r)

(* type/gadt-refined-index: [name] is the GADT as written, [r] the refinement. *)
let refined_index ctx ~loc ~path name r =
  report ctx
    (Diag.make ~code:"type/gadt-refined-index" ~span:loc ~path
       ~fixes:[ hint "refine a constructor argument or a function parameter instead" ]
       (Printf.sprintf "refinement in an index of GADT `%s`: %s" name (Ast.ty_text r)))

(* type/gadt-phantom-index: OCaml sees one type where nl sees many *)
let phantom_index ctx ~loc ~path name (w : Ast.ty) =
  match w with
  | Ast.TName (p, n, _) -> (
      match Env.lookup_type ctx.env p n with
      | Some d when d.tshim <> None && d.tphantom <> [] ->
          report ctx
            (Diag.make ~code:"type/gadt-phantom-index" ~span:loc ~path
               ~fixes:[ hint "index the GADT by an nl type, or make the handle a record holding the shim type" ]
               (Printf.sprintf "`%s` is a phantom shim type: OCaml sees one type for all its states, so it cannot index GADT `%s`" (Nli.clip 30 (qual p n)) (Nli.clip 30 name)))
      | _ -> ())
  | _ -> ()

(* ---------- once types at written types ---------- *)

let once_on ctx = ctx.st.once_types <> [] || ctx.st.affine_names <> [] || Env.prelude_once () <> []

(* the cells of the affine names in force, as [tbl] (the annotation variables being resolved) binds them *)
let affine_cells ctx (tbl : (string * Ty.t) list ref) =
  List.filter_map (fun n -> match Option.map Ty.repr (List.assoc_opt n !tbl) with Some (Ty.TVar r) -> Some r | _ -> None) ctx.st.affine_names

(* [t] (resolved: aliases expanded) is once here *)
let ty_once ctx tbl t = Env.once ~affine:(affine_cells ctx tbl) ctx.env t

(* The first node of the resolved [t], outermost first, where a once type is a type argument of a
   head that is neither pass-through nor once: the head and the once argument. Rows and tuples
   pass once-ness through. *)
let rec ty_container ctx tbl t : (Ty.path * Ty.t) option =
  match Ty.repr t with
  | Ty.TCon (p, args) -> (
      let holder = not (Ty.once_pass_through p || Env.type_once ctx.env p) in
      match if holder then List.find_opt (ty_once ctx tbl) args else None with
      | Some a -> Some (p, a)
      | None -> List.find_map (ty_container ctx tbl) args)
  | TTuple ts -> List.find_map (ty_container ctx tbl) ts
  | TArrow (_, a, b) -> List.find_map (ty_container ctx tbl) [ a; b ]
  | TRow r -> List.find_map (fun (_, p) -> Option.bind p (ty_container ctx tbl)) (Ty.view_row r).tags
  | TVar _ -> None

let container_diag ~loc ~path (p, a) =
  Nli.in_container_diag ~span:loc ~path (Ty.path_to_string p, Ty.to_string a)

(* once/in-container at the written application [d args] (its arguments were checked as written):
   a holder head with a once argument; an alias applied to arguments, whose expansion [res] puts
   one in a holder although no argument does (aliases expand, so once-ness
   is decided on the expansion) *)
let check_container ctx tbl ~loc ~path (d : Env.tydecl) args res =
  if once_on ctx then
    match d.tdef with
    | `Alias _ when args <> [] ->
        if not (List.exists (fun a -> ty_container ctx tbl a <> None) args) then
          Option.iter (fun x -> report ctx (container_diag ~loc ~path x)) (ty_container ctx tbl res)
    | `Alias _ -> ()
    | _ ->
        if not (Ty.once_pass_through d.tpath || d.tonce) then
          Option.iter (fun a -> report ctx (container_diag ~loc ~path (d.tpath, a))) (List.find_opt (ty_once ctx tbl) args)

let rec resolve_in ctx (tbl : (string * Ty.t) list ref) ~mode ~loc ~path (t : Ast.ty) : Ty.t =
  let go = resolve_in ctx tbl ~mode ~loc ~path in
  match t with
  | TVar name -> (
      match List.assoc_opt name !tbl with
      | Some v -> v
      | None -> (
          match Env.lookup_type ctx.env [] name with
          | Some d -> apply_decl ctx ~loc ~path name d []
          | None ->
              if declared_later ctx "t" name then (
                later_diag ctx ~loc ~path ~kind:"t" ~key:name name;
                sentinel ctx)
              else if mode = `Local && List.mem_assoc name ctx.st.abs_scope then List.assoc name ctx.st.abs_scope
              else if String.length name = 1 && mode <> `Decl then (
                let v =
                  match mode with `Gctor -> Ty.fresh_var 1 | `Quant -> Ty.fresh_var (ctx.level + 1) | _ -> Ty.fresh_var ctx.level
                in
                (match (mode, v) with `Local, Ty.TVar r -> ctx.st.written_tvs <- (r, name) :: ctx.st.written_tvs | _ -> ());
                tbl := (name, v) :: !tbl;
                v)
              else if String.length name = 1 then (
                let v =
                  unknown_type ctx ~loc ~path name ~fallback:(Printf.sprintf "add %s to the parameters in the type's head" name)
                    (Printf.sprintf "type variable %s is not declared in the type's head" name)
                in
                tbl := (name, v) :: !tbl;
                v)
              else if declared_later ctx "t" name then (
                later_diag ctx ~loc ~path ~kind:"t" ~key:name name;
                sentinel ctx)
              else unknown_type ctx ~loc ~path name (Printf.sprintf "unknown type %s" name)))
  | TName (p, name, written) -> (
      let args = List.map go written in
      if self_qualified ctx ~loc ~path p name then sentinel ctx else
      match Env.lookup_type ctx.env p name with
      | Some d ->
          (match d.tdef with
          | `Gadt _ -> Option.iter (refined_index ctx ~loc ~path (qual p name)) (List.find_map first_refine written);
              List.iter (phantom_index ctx ~loc ~path (qual p name)) written
          | `Alias body ->
              (* an alias whose body puts the parameter anywhere under a GADT head *)
              List.iteri
                (fun i w ->
                  match (first_refine w, List.nth_opt d.tparams i) with
                  | Some r, Some id -> Option.iter (fun g -> refined_index ctx ~loc ~path g r) (gadt_index_of ctx id body)
                  | _ -> ())
                written
          | _ -> ());
          let res = apply_decl ctx ~loc ~path (qual p name) d args in
          check_container ctx tbl ~loc ~path d args res;
          res
      | None when (p = [] && declared_later ctx "t" name) || (match p with m :: _ -> declared_later ctx "m" m | [] -> false) ->
          (match p with
          | m :: _ -> later_diag ctx ~loc ~path ~kind:"m" ~key:m (qual p name)
          | [] -> later_diag ctx ~loc ~path ~kind:"t" ~key:name name);
          sentinel ctx
      | None -> unknown_type ctx ~loc ~path (qual p name) (Printf.sprintf "unknown type %s" (qual p name)))
  | TTuple ts -> Ty.TTuple (List.map go ts)
  | TArrow (args, r) ->
      let args = List.map (fun (n, a) -> (Ast.lbl_of_name n, go a)) args in
      Ty.larrows args (go r)
  | TRefine (_, t, p) -> record_pred ctx p; go t
  | TSendable t -> go t
  | TResult (t, Row tags) ->
      let t = go t in
      let payload = function [] -> None | [ x ] -> Some (go x) | xs -> Some (Ty.TTuple (List.map go xs)) in
      let tags = List.map (fun (c, ts) -> (c, payload ts)) tags in
      let clashes = List.filter (fun (c, _) -> is_declared_ctor ctx c) tags in
      if clashes <> [] then (
        (* the declared constructor wins: the error type is unknown, nothing cascades *)
        List.iter (fun (c, _) -> ctor_clash ctx ~loc ~path c) clashes;
        Ty.result_ t (sentinel ctx))
      else (
        List.iter (fun (c, p) -> tag_use ctx ~loc ~path c p) tags;
        (* a tag written twice is one tag; a second payload was reported by tag_use *)
        let tags = List.fold_left (fun acc (c, p) -> if List.mem_assoc c acc then acc else acc @ [ (c, p) ]) [] tags in
        Ty.result_ t (closed_row tags))
  | TResult (t, RowType e) ->
      let t = go t in
      Ty.result_ t (go e)

let resolve_ty ctx ~implicit_vars t =
  let loc, path = ctx.st.here in
  resolve_in ctx (ref []) ~mode:(if implicit_vars then `Quant else `Local) ~loc ~path t

let lit_ty = function
  | LInt _ -> Ty.int_ | LFloat _ -> Ty.float_ | LString _ -> Ty.string_ | LChar _ -> Ty.char_ | LBool _ -> Ty.bool_
  | LUnit -> Ty.unit_

(* ---------- comparability (03 §5) ---------- *)

let rec in_prelude (m : Env.modenv) (root : Env.modenv) =
  m == root || Hashtbl.fold (fun _ sub acc -> acc || in_prelude m sub) root.modules false

(* the prelude time types are abstract and keep `=` and `<` refused (a
   prelude opaque type is otherwise comparable); their equal-t, compare-t, before? and after? are the API *)
let time_abstract = [ ([ "Instant" ], "t"); ([ "Duration" ], "t"); ([ "Date" ], "t"); ([ "Tz" ], "t"); ([ "Datetime" ], "t"); ([ "Eio"; "Mono" ], "stamp") ]

(* the Sql handles and wire values are abstract too; a query, a connection or a pool is
   a handle, a value or row is compared after decoding *)
let sql_abstract =
  [ ([ "Sql" ], "query"); ([ "Sql" ], "conn"); ([ "Sql" ], "pool"); ([ "Sql" ], "value"); ([ "Sql" ], "row"); ([ "Mssql" ], "query"); ([ "Mssql" ], "conn");
    ([ "Mssql" ], "pool") ]

(* a compiled pattern holds a cyclic state graph and a mutex; a match is compared by its text *)
let regex_abstract = [ ([ "Regex" ], "t"); ([ "Regex" ], "match") ]

(* a Basic tree may hold a NaN float, so structural equality is not JSON equality *)
let json_basic_abstract = [ ([ "Yojson"; "Basic" ], "t") ]

(* an origin may hold an Atomic quota, a request a Secret.t, a client closures; a response
   is compared through its accessors; a trust is decoded certificates, never compared *)
let https_abstract =
  [ ([ "Https" ], "origin"); ([ "Https" ], "request"); ([ "Https" ], "response"); ([ "Https" ], "client"); ([ "Https" ], "trust") ]

(* a node, effect, subscription, handle or wire value holds functions or the world; it is never compared *)
let ui_abstract =
  [ ([ "Ui" ], "fx"); ([ "Ui" ], "sub"); ([ "Ui" ], "node"); ([ "Ui" ], "attr"); ([ "Ui" ], "program"); ([ "Ui" ], "env");
    ([ "Ui" ], "request"); ([ "Ui" ], "form"); ([ "Ui" ], "now"); ([ "Ui" ], "response"); ([ "Ui"; "Test" ], "t") ]

(* the fix hint for a comparison refused on the time type of module [m] *)
let time_compare_hint = function
  | [ "Tz" ] -> "compare zones by Tz.name"
  | [ "Duration" ] -> "use Duration.equal-t, Duration.compare-t, Duration.shorter? or Duration.longer?"
  | [ "Datetime" ] -> "use Datetime.equal-t or Datetime.compare-t, or compare the instants"
  | [ "Eio"; "Mono" ] -> "compare stamps with Eio.Mono.before?, or take Eio.Mono.since"
  | mp -> let m = String.concat "." mp in Printf.sprintf "use %s.equal-t, %s.compare-t, %s.before? or %s.after?" m m m m

(* [Some (reason, hint)]: why [t] cannot be compared, and a fix hint specific to that reason if any *)
let not_comparable ctx t =
  let special = ref None in
  let rec why visited t =
    match Ty.repr t with
    | Ty.TVar _ -> None
    | TArrow _ -> Some "a function type"
    | TTuple ts -> List.find_map (why visited) ts
    | TRow r -> List.find_map (fun (_, p) -> Option.bind p (why visited)) (Ty.view_row r).tags
    | TCon ({ modpath = []; name = ("ref" | "array" | "atomic" | "mutex") as n }, _) -> Some ("the mutable type " ^ n)
    | TCon (p, args) -> (
        match List.find_map (why visited) args with
        | Some r -> Some r
        | None when List.mem p visited -> None
        | None -> (
            match type_home ctx p with
            | None -> None
            | Some (m, d) -> (
                let visited = p :: visited in
                match d.tdef with
                | `Abstract ->
                    if p.modpath = [ "Secret" ] && p.name = "t" then (
                      special := Some "compare secrets with Secret.equal?";
                      Some "the secret type Secret.t")
                    else if List.mem (p.modpath, p.name) time_abstract then (
                      special := Some (time_compare_hint p.modpath);
                      Some ("the time type " ^ Ty.path_to_string p))
                    else if List.mem (p.modpath, p.name) sql_abstract then (
                      special := Some "compare the decoded rows, not the handles";
                      Some ("the Sql handle type " ^ Ty.path_to_string p))
                    else if List.mem (p.modpath, p.name) regex_abstract then (
                      special := Some "compare the matched text (Regex.matched), not compiled patterns or matches";
                      Some ("the Regex type " ^ Ty.path_to_string p))
                    else if List.mem (p.modpath, p.name) json_basic_abstract then (
                      special := Some "compare Yojson.Basic.to-string or use Yojson.Basic.equal?";
                      Some ("the JSON type " ^ Ty.path_to_string p))
                    else if List.mem (p.modpath, p.name) https_abstract then (
                      special := Some "compare Https.host-of, Https.status-of, Https.Test.request-line or the decoded body, not the values themselves";
                      Some ("the Https type " ^ Ty.path_to_string p))
                    else if List.mem (p.modpath, p.name) ui_abstract then (
                      special := Some "compare the world's data, not UI values: a node, effect or handle holds functions";
                      Some ("the Ui value type " ^ Ty.path_to_string p))
                    else if in_prelude m ctx.env.prelude_env then None
                    else Some ("the abstract type " ^ Ty.path_to_string p)
                | `Alias t -> why visited t
                | `Record fs ->
                    List.find_map
                      (fun f ->
                        match Hashtbl.find_opt m.fields f with
                        | Some (fi : Env.field_info) when fi.fmutable ->
                            Some (Printf.sprintf "the record %s with mutable field %s" (Ty.path_to_string p) f)
                        | Some fi -> why visited fi.fty
                        | None -> None)
                      fs
                | `Variant cs | `Gadt cs ->
                    (* a GADT is comparable as a variant is: its constructors' own variables are type
                       variables here. A locally abstract constant (["$abs"; id] paths) has no
                       [type_home], so it is comparable like a type variable: the type-variable gap of
                       03 §5. *)
                    List.find_map
                      (fun c ->
                        match Hashtbl.find_opt m.ctors c with
                        | Some (ci : Env.ctor_info) -> List.find_map (why visited) ci.cargs
                        | None -> None)
                      cs)))
  in
  let r = why [] t in
  Option.map (fun w -> (w, !special)) r

let comparisons = [ "="; "<>"; "<"; "<="; ">"; ">="; "compare" ]

let rec has_unbound t =
  match Ty.repr t with
  | Ty.TVar _ -> true
  | TCon (_, a) | TTuple a -> List.exists has_unbound a
  | TArrow (_, a, b) -> has_unbound a || has_unbound b
  | TRow r -> List.exists (fun (_, p) -> match p with Some p -> has_unbound p | None -> false) (Ty.view_row r).tags

let not_comparable_diag ~loc ~path ~env op t (why, special) =
  Diag.make ~code:"type/not-comparable" ~span:loc ~path ~env ~actual:(Ty.to_string t)
    ~fixes:
      [ hint
          (match special with
           | Some h -> h
           | None -> "compare a projection, or use the type's equal/compare function (derive eq compare)") ]
    (Printf.sprintf "%s cannot compare values of type %s: it contains %s" op (Ty.to_string t) why)

(* A comparison checked now if its operand type is known, else queued and re-checked by
   [flush_comparisons] at the end of the enclosing top-level definition. An operand still
   unresolved then is accepted (polymorphic comparison on a variable instantiated later: deferred). *)
let comparison ctx ~loc ~path op t =
  if not (has_sentinel ctx t) then
    match not_comparable ctx t with
    | Some why -> report ctx (not_comparable_diag ~loc ~path ~env:(env_excerpt ctx) op t why)
    | None -> if has_unbound t then ctx.st.cmps <- (t, op, loc, path, env_excerpt ctx) :: ctx.st.cmps

let flush_comparisons ctx =
  let q = List.rev ctx.st.cmps in
  ctx.st.cmps <- [];
  List.iter
    (fun (t, op, loc, path, env) ->
      if not (has_sentinel ctx t) then
        match not_comparable ctx t with Some why -> report ctx (not_comparable_diag ~loc ~path ~env op t why) | None -> ())
    q

(* ---------- syntactic helpers ---------- *)

(* a listing's labels resolve in the module of its first qualified label, in any position
   (one qualified label qualifies the rest); [] when none is qualified *)
let label_path (names : ident list) =
  Option.value ~default:[] (List.find_map (fun (f : ident) -> match Env.split_label f.name with [], _ -> None | p, _ -> Some p) names)

let unqualify (f : ident) : ident = { f with name = snd (Env.split_label f.name) }

let rec nonexpansive ctx (e : Ast.expr) =
  match e.e with
  | ELit _ | EVar _ | ELambda _ -> true
  | ECtor (_, _, es) | ETuple es | EList es -> List.for_all (nonexpansive ctx) es
  | ERecord fs ->
      let mutable_record =
        let qual = label_path (List.map fst fs) in
        match fs with
        | (f, _) :: _ -> (
            match Env.lookup_field_in ctx.env qual (unqualify f).name with
            | Some fi ->
                List.exists
                  (fun n -> match Env.lookup_field_in ctx.env qual n with Some g -> g.fmutable | None -> false)
                  fi.all_fields
            | None -> false)
        | [] -> false
      in
      (not mutable_record) && List.for_all (fun (_, x) -> nonexpansive ctx x) fs
  | EAnnot (x, _) | EField (x, _) -> nonexpansive ctx x
  | _ -> false

(* ---------- expressions ---------- *)

(* the prelude measures and the prelude module whose length function each names (06 §3) *)
let measure_modules = [ ("len", "List"); ("alen", "Array"); ("slen", "String") ]

(* the ambient-IO names; the stdout lint (test_serve) exempts this one line by its lint-allow marker *)
let ambient_io = [ "print_endline"; "print_string"; "Printf.printf" ] (* lint-allow: ambient-io spelling table *)

(* OCaml spellings that are not nl names: the name, the fix title and the replacement, if any (10 §4) *)
let spelling_hint key =
  let use r = Some (Printf.sprintf "use %s" r, Some r) in
  match key with
  | "string_of_int" -> use "Int.to_string"
  | "int_of_string" -> use "Int.of_string?"
  | "float_of_int" -> use "Float.of_int"
  | "string_of_float" -> use "Float.to_string"
  | "List.hd" | "List.tl" | "List.nth" | "List.find" | "List.assoc" -> use (key ^ "?")
  | _ when List.mem key ambient_io -> Some ("ambient IO is not in the prelude; take an Eio.stdout capability (03 §8)", None)
  | _ -> (
      match List.assoc_opt key measure_modules with
      | Some m ->
          let r = m ^ ".length" in
          Some (Printf.sprintf "%s is a measure, valid in predicates only; in code use %s" key r, Some r)
      | None -> None)

(* A pred written here (06 §2.4): the innermost declaration visible from the current module. *)
let pred_lookup ctx path name =
  let cur = Env.module_path ctx.env in
  let rec is_prefix a b = match (a, b) with [], _ -> true | x :: a, y :: b -> x = y && is_prefix a b | _ :: _, [] -> false in
  let visible (pm, n, _) =
    n = name && (if path = [] then is_prefix pm cur else List.exists (fun k -> pm = List.filteri (fun i _ -> i < k) cur @ path) (List.init (List.length cur + 1) Fun.id))
  in
  match List.sort (fun (a, _, _) (b, _, _) -> compare (List.length b) (List.length a)) (List.filter visible ctx.st.preds) with
  | (_, _, t) :: _ -> Some t
  | [] -> None

(* [path] under a prelude module (its head names the prelude's module, not a user one), each segment
   that is not a submodule replaced by its nearest one; [(corrected, modenv)] of the deepest module reached, None
   when the head is no prelude module. *)
let prelude_module ctx path =
  let pre = ctx.env.prelude_env in
  match path with
  | [] -> None
  | m :: _ -> (
      match (Hashtbl.find_opt pre.modules m, Env.lookup_module ctx.env [ m ]) with
      | Some pm, Some um when pm == um ->
          let rec walk (env : Env.modenv) acc = function
            | [] -> Some (List.rev acc, env)
            | seg :: rest -> (
                match Hashtbl.find_opt env.modules seg with
                | Some sub -> walk sub (seg :: acc) rest
                | None -> (
                    match nearest seg (keys env.modules) with
                    | Some c -> walk (Hashtbl.find env.modules c) (c :: acc) rest
                    | None -> Some (List.rev acc, env)))
          in
          walk pre [] path
      | _ -> None)

(* the help line of an unbound name under a prelude module: its five nearest items and the command listing them all *)
let prelude_listing ~path ~name (mp, (m : Env.modenv)) =
  let q = String.concat "." mp in
  let ranked = List.sort compare (List.map (fun v -> (edit_distance name v, v)) (keys m.values)) in
  let near = List.filteri (fun i _ -> i < 5) (List.map snd ranked) in
  let missing = if mp <> path then Printf.sprintf "%s is not a prelude module; " (String.concat "." path) else "" in
  if near = [] then Printf.sprintf "%slist %s's items with: nl sig %s" missing q q
  else Printf.sprintf "%snearest in %s: %s; list them all with: nl sig %s" missing q (String.concat ", " near) q

let unbound_value ctx (e : Ast.expr) path name =
  let key = qual path name in
  match Hashtbl.find_opt ctx.st.unbound key with
  | Some s -> s
  | None when (path = [] && declared_later ctx "v" name) || (match path with m :: _ -> declared_later ctx "m" m | [] -> false) ->
      (match path with
      | m :: _ -> later_diag ctx ~loc:e.loc ~path:e.path ~kind:"m" ~key:m key
      | [] -> later_diag ctx ~loc:e.loc ~path:e.path ~kind:"v" ~key:name key);
      let s = sentinel ctx in
      Hashtbl.replace ctx.st.unbound key s;
      s
  | None ->
      let cands =
        match path with
        | [] ->
            List.map fst (Env.local_types ctx.env)
            @ List.concat_map (fun (m : Env.modenv) -> keys m.values) (Env.all_scopes ctx.env)
        | p -> ( match Env.lookup_module ctx.env p with Some m -> keys m.values | None -> [])
      in
      (* an unqualified name may also be a prelude module's item: suggest List.length for lenght *)
      let qualified () =
        if path <> [] then None
        else
          let pre = ctx.env.prelude_env in
          let pairs =
            List.concat_map
              (fun mn -> match Hashtbl.find_opt pre.modules mn with Some m -> List.map (fun v -> (v, mn ^ "." ^ v)) (keys m.values) | None -> [])
              (List.sort compare (keys pre.modules))
          in
          Option.map (fun c -> List.assoc c pairs) (nearest name (List.map fst pairs))
      in
      (* other languages' equality spellings name the nl operator, not the nearest name (02 §4) *)
      let operator_alias = [ ("==", "="); ("!=", "<>"); ("===", "=") ] in
      let suggestion =
        match (path, List.assoc_opt name operator_alias) with
        | [], Some op -> Some op
        | _ -> (
            match nearest name cands with
            | Some c -> Some (qual path c)
            | None -> (
                match (cands, prelude_module ctx path) with
                | [], Some (mp, m) when mp <> path ->
                    if Hashtbl.mem m.values name then Some (qual mp name) else Option.map (qual mp) (nearest name (keys m.values))
                | _ -> qualified ()))
      in
      (* where to look next, for a name under (or suggested from) a prelude module *)
      let listing =
        match (path, suggestion) with
        | [], Some c when String.contains c '.' && qualified () = Some c ->
            let mq = String.sub c 0 (String.rindex c '.') in
            Some (Printf.sprintf "list %s's items with: nl sig %s" mq mq)
        | [], _ -> None
        | _ -> Option.map (prelude_listing ~path ~name) (prelude_module ctx path)
      in
      let fixes =
        match (spelling_hint key, suggestion) with
        | Some (title, Some r), _ -> [ replace_fix ctx ~applicability:Maybe ~path:e.path title r ]
        | Some (title, None), _ -> [ hint title ]
        | None, Some c -> [ replace_fix ctx ~applicability:Maybe ~path:e.path (Printf.sprintf "use %s" c) c ]
        | None, None -> [ hint (Printf.sprintf "define %s or open the module that provides it" key) ]
      in
      let fixes = match (spelling_hint key, listing) with None, Some l -> fixes @ [ hint l ] | _ -> fixes in
      report ctx
        (Diag.make ~code:"type/unbound" ~span:e.loc ~path:e.path ~env:(env_excerpt ctx) ~fixes
           (Printf.sprintf "unbound name %s" key));
      let s = sentinel ctx in
      Hashtbl.replace ctx.st.unbound key s;
      s

let unbound_ctor ctx ~loc ~path qpath name =
  let key = "ctor:" ^ qual qpath name in
  match Hashtbl.find_opt ctx.st.unbound key with
  | Some _ -> ()
  | None when declared_later ctx "c" name ->
      later_diag ctx ~loc ~path ~kind:"c" ~key:name (qual qpath name);
      Hashtbl.replace ctx.st.unbound key (sentinel ctx)
  | None ->
      let cands = List.concat_map (fun (m : Env.modenv) -> keys m.ctors) (Env.all_scopes ctx.env) in
      let fixes =
        match nearest name cands with
        | Some c -> [ hint (Printf.sprintf "use constructor %s" c) ]
        | None -> [ hint (Printf.sprintf "declare a type with constructor %s" name) ]
      in
      report ctx
        (Diag.make ~code:"type/unbound" ~span:loc ~path ~fixes
           (Printf.sprintf "unbound constructor %s" (qual qpath name)));
      Hashtbl.replace ctx.st.unbound key (sentinel ctx)

let inst_ctor ctx (ci : Env.ctor_info) =
  match Ty.instantiate ctx.level { vars = ci.cparams; rvars = []; body = TTuple (ci.cresult :: ci.cargs) } with
  | Ty.TTuple (r :: a) -> (r, a)
  | _ -> assert false

(* The record type of [fi] and the types of [names], under one instantiation. *)
let inst_fields ?(qual = []) ctx (fi : Env.field_info) names =
  let tys =
    List.map
      (fun n ->
        match Env.lookup_field_in ctx.env qual n with
        | Some g when g.ftype_name = fi.ftype_name && g.fparams == fi.fparams -> g.fty
        | _ -> Ty.fresh_var ctx.level)
      names
  in
  match Ty.instantiate ctx.level { vars = fi.fparams; rvars = []; body = TTuple (fi.frecord :: fi.fty :: tys) } with
  | Ty.TTuple (r :: f :: ts) -> (r, f, List.combine names ts)
  | _ -> assert false

let missing_field ctx ~loc ~path ?(missing = []) ?(fixes = []) msg =
  let fixes = if fixes = [] then [ hint "use only the fields the record type declares" ] else fixes in
  report ctx (Diag.make ~code:"type/missing-field" ~span:loc ~path ~missing ~fixes msg)

let no_field ctx ~loc ~path name =
  if declared_later ctx "f" name then later_diag ctx ~loc ~path ~kind:"f" ~key:name name
  else missing_field ctx ~loc ~path (Printf.sprintf "no record type has a field %s" name)

(* ONE diagnostic for every unknown field of a listing (10 §5). [unknowns]: (name, position in the
   listing); [key_path i]: the path of the i-th key. The maybe fix renames the first unknown key to
   the first missing field, else to the nearest declared one. *)
let unknown_fields ctx ~loc ~path ~(fi : Env.field_info) ?owner ?key_path ?(missing = []) unknowns =
  let names = List.map fst unknowns in
  let pl l = if List.length l = 1 then "" else "s" in
  let owner = match owner with Some o -> o | None -> "type " ^ fi.ftype_name in
  let msg = Printf.sprintf "no field%s %s in %s" (pl names) (String.concat ", " names) owner in
  let msg = if missing = [] then msg else Printf.sprintf "%s; it lacks field%s %s" msg (pl missing) (String.concat ", " missing) in
  let fixes =
    match (key_path, unknowns) with
    | Some kp, (u, i) :: _ -> (
        let target = match missing with m :: _ -> Some m | [] -> nearest u fi.all_fields in
        match target with
        | Some m -> [ replace_fix ctx ~applicability:Maybe ~path:(kp i) (Printf.sprintf "rename %s to %s" u m) m ]
        | None -> [])
    | _ -> []
  in
  missing_field ctx ~loc ~path ~missing ~fixes msg

(* a listing's qualifier ([label_path]); two different qualifiers in one listing are
   type/mixed-qualifier, reported once, and the first is used *)
let label_path_s ctx ~loc ~path (labels : string list) =
  let quals = List.filter_map (fun l -> match Env.split_label l with [], _ -> None | q, _ -> Some q) labels in
  (match List.sort_uniq compare quals with
   | _ :: _ :: _ ->
       report ctx
         (Diag.make ~code:"type/mixed-qualifier" ~span:loc ~path
            ~fixes:[ hint "write every label with the record's module, or qualify only one" ]
            "labels of one record use one qualifier")
   | _ -> ());
  match quals with q :: _ -> q | [] -> []

let first_field ?(qual = []) ctx (names : ident list) = List.find_map (fun (f : ident) -> Env.lookup_field_in ctx.env qual f.name) names

(* ---------- inline record constructors ---------- *)

(* The payload's fields as a record's would be described to the record diagnostics; its type name
   is the constructor's type, the owner text names the constructor. *)
let inline_fi (ci : Env.ctor_info) names : Env.field_info =
  { ftype_name = ci.cty; fty = ci.cresult; fparams = ci.cparams; frecord = ci.cresult; fmutable = false;
    all_fields = names; fprivate = ci.cprivate }

let inline_owner c = Printf.sprintf "the inline record of %s" c
let inline_shape c names = Printf.sprintf "(%s {%s})" c (String.concat " " names)

(* type/inline-record: [c]'s payload used as a value *)
let inline_refused ctx ~loc ~path c names =
  report ctx
    (Diag.make ~code:"type/inline-record" ~span:loc ~path
       ~fixes:[ hint (Printf.sprintf "name the fields: %s" (inline_shape c names)) ]
       (Printf.sprintf
          "the payload of %s is an inline record, which is not a value: build it as (%s {%s}) and match it as %s or (%s _)" c c
          (String.concat " " (List.map (fun n -> n ^ " e") names))
          (inline_shape c names) c))

let is_error_row_tag ctx path name args =
  name = "Error" && path = []
  && match args with
     | [ ({ e = ECtor ([], c, _); _ } : Ast.expr) ] -> Env.lookup_ctor ctx.env [] c = None && not (declared_later ctx "c" c)
     | _ -> false

(* 11 §6: a constructor or record of a type [private] to module [owner] built outside it; [what] is
   the constructor's or the record type's name *)
let private_ctor ctx ~loc ~path what owner =
  Option.iter
    (fun m ->
      report ctx
        (Diag.make ~code:"type/private-ctor" ~span:loc ~path
           ~fixes:[ hint (Printf.sprintf "build the value with a function of module %s" m) ]
           (Printf.sprintf "`%s` is private to module `%s`; call one of its constructor functions" what m)))
    owner

let payload_of = function [] -> None | [ t ] -> Some t | ts -> Some (Ty.TTuple ts)

type probe = { target : int list; mutable hit : (Tast.expr * (string * Ty.t) list) option }

let probe : probe option ref = ref None

(* the ids of [t]'s unbound type variables above [level]: those [Ty.generalize level] quantifies *)
let gen_ids level t =
  let acc = ref [] in
  let rec go t =
    match Ty.repr t with
    | Ty.TVar { contents = Unbound (id, l) } -> if l > level && not (List.mem id !acc) then acc := id :: !acc
    | TVar _ -> ()
    | TCon (_, a) | TTuple a -> List.iter go a
    | TArrow (_, a, r) -> go a; go r
    | TRow r -> List.iter (fun (_, p) -> Option.iter go p) (Ty.view_row r).tags
  in
  go t;
  List.rev !acc

(* a pattern variable's type as Infer checked it (the Once pass decides a
   constructor payload's once-ness from it, whatever type declares the constructor) *)
let record_pat_ty ctx (id : ident) ty = ctx.st.pat_types <- (local_ml id, id.loc, id.ipath, ty) :: ctx.st.pat_types

let record_gen ctx (x : Tast.expr) ids = if ids <> [] then ctx.st.let_gen <- (x, ids) :: ctx.st.let_gen

(* One match arm's GADT pattern state: the instantiation cells of every GADT
   constructor pattern checked so far in the arm, with their written names (skolemised after the
   whole pattern), and the first refinement that did not succeed (reported by the caller). Both
   outcomes carry the constructor and the scrutinee-side type at that sub-pattern; [`Impossible]
   also the constructor's instantiated result. An or-pattern is impossible only when every
   alternative is (one impossible alternative leaves the arm [`Ok]). *)
type gpat = {
  mutable cells : (Ty.tv ref * string) list;
  mutable outcome :
    [ `Ok
    | `Impossible of string * Ty.t * Ty.t
    | `Not_abstract of string * Ty.t * [ `Flexible of Ty.t | `Abstract_type of Ty.path | `Unknown_scrutinee ] ];
  mutable owners : (Ty.tv ref * string) list;  (* each cell -> the constructor whose pattern made it *)
  mutable alt_imps : (int * string * Ty.t * Ty.t) list;
      (* impossible alternatives of an arm that stays possible: 1-based index, as [`Impossible] *)
  mutable refined : bool;  (* some GADT constructor pattern was refined *)
  mutable split_or : bool;  (* some or-pattern kept equations common to its alternatives (Tast.clause) *)
  guarded : bool;  (* the arm has a guard: its or-patterns keep no equations *)
}

(* type/gadt-not-abstract for clause [c]: one message shape per reason; [scrut] is the
   match's scrutinee and its type (the hint names a variable scrutinee when the unknown type is its
   whole type). *)
let not_abstract_diag ~names ~scrut:((s : Ast.expr), sty) (c : Ast.clause) (name, ty, why) =
  let msg, fix =
    match why with
    | `Unknown_scrutinee ->
        let tys = Ty.to_string ty in
        ( Printf.sprintf "the scrutinee's type is unknown where GADT constructor `%s` is matched; annotate it" name,
          match s.e with
          | EVar ([], x) when Ty.repr ty == Ty.repr sty -> Printf.sprintf "annotate the parameter (%s : %s)" x.name tys
          | _ -> Printf.sprintf "annotate the scrutinee, (: .. %s)" tys )
    | `Flexible v ->
        let r, x = match Ty.to_strings ~names [ ty; v ] with [ r; x ] -> (r, x) | _ -> ("", "") in
        ( Printf.sprintf "matching `%s` refines index `%s` of %s, which is not locally abstract here" name x r,
          Printf.sprintf "match in a top-level fn annotated with %s" r )
    | `Abstract_type p ->
        let ps = Ty.path_to_string p in
        (* the scrutinee's own (abstract, so not injective) head is a type, not an index of it *)
        let what = match Ty.repr ty with Ty.TCon (q, _) when q = p -> "type" | _ -> "index" in
        (Printf.sprintf "cannot refine %s %s of %s: %s is abstract here" what ps (Ty.to_string ty) ps, "export the index type transparently")
  in
  Diag.make ~code:"type/gadt-not-abstract" ~span:c.cloc ~path:c.cpath ~fixes:[ hint fix ] msg

let rec infer_expr ctx e = elab ctx e None
and check_expr ctx e t = elab ctx e (Some t)

(* [check_expr] at a join with no expectation ([state.join_at]) *)
and join_check ?hint ctx (e : Ast.expr) t =
  let saved = ctx.st.join_at and saved_hint = ctx.st.join_hint in
  ctx.st.join_at <- Some e.path;
  ctx.st.join_hint <- hint;
  Fun.protect
    ~finally:(fun () ->
      ctx.st.join_at <- saved;
      ctx.st.join_hint <- saved_hint)
    (fun () -> check_expr ctx e t)

(* Every node whose type is not built from the expectation passes here with its own inferred type;
   its error row counts as producible (error/unused-tag). Constructions are excluded: a tag
   construction notes its tag, an (Error e) forward its row, and [let?] its operands. *)
and finish ctx e (te : Tast.expr) want =
  (match te.e with Ctor _ | LetQ _ | Coerce _ -> () | _ -> note_produced ctx te.ty);
  match want with None -> te | Some t -> expect ctx e te t

(* [nl type --node PATH] (10 §3): the first expression elaborated at [PATH] records its typed node
   and the locals in scope there (innermost first, as for diagnostics' [env]). *)
and elab ctx (e : Ast.expr) (want : Ty.t option) : Tast.expr =
  let te = elab_node ctx e want in
  (match !probe with
  | Some p when p.target = e.path && p.hit = None -> p.hit <- Some (te, Env.local_types ctx.env)
  | _ -> ());
  te

and elab_node ctx (e : Ast.expr) (want : Ty.t option) : Tast.expr =
  let node ty d = finish ctx e (mk e ty d) want in
  match e.e with
  | ELit l -> node (lit_ty l) (Lit l)
  | EVar (path0, id) when path0 <> [] && self_qualified ctx ~loc:e.loc ~path:e.path path0 id.name ->
      node (sentinel ctx) (Var { ml = id.name; path = path0; pure = false; def = None; nli = None; lemma = false })
  | EVar (path0, id) -> (
      let lookup path0 id =
        match defsite ctx id path0 with
        | `Found r -> Some r
        | `Unbound -> None
        | `Use_site -> Option.map (fun vi -> (vi, path0)) (Env.lookup_value ctx.env id path0)
      in
      (* in a measure body an otherwise unbound len, alen or slen is the prelude length function,
         which is the prelude measure of that name (06 §3) *)
      let path0, id, found =
        match (lookup path0 id, path0, id.name) with
        | None, [], ("len" | "alen" | "slen") when ctx.st.in_measure || ctx.st.in_pred ->
            let m = List.assoc id.name measure_modules in
            let id = { id with name = "length"; mark = None } in
            ([ m ], id, lookup [ m ] id)
        | found, _, _ -> (path0, id, found)
      in
      match found with
      | Some (vi, path) ->
          let local = path = [] && Env.is_local ctx.env id in
          let ty = Ty.instantiate ctx.level vi.scheme in
          if ctx.strict && List.mem Nli.Effect_ambient vi.attrs then begin
            let q = String.concat "." (path @ [ id.name ]) in
            report ctx
              (Diag.make ~code:"type/ambient" ~span:e.loc ~path:e.path
                 ~fixes:[ hint "take an Eio capability as a parameter" ]
                 (Printf.sprintf "`%s` performs ambient IO; pass a capability instead" q))
          end;
          (* the Once pass reads a user value's info at each occurrence (R-poly, borrows) *)
          (match vi.origin with
          | `User _ when (not local) && (vi.scheme.vars <> [] || Env.affine vi <> [] || Env.borrow vi <> []) ->
              ctx.st.uvals <- ((e.loc, e.path), vi) :: ctx.st.uvals
          | _ -> ());
          node ty (Var { ml = (if local then local_ml id else vi.ml_name); path; pure = List.mem Nli.Pure vi.attrs; def = (if local || Env.user_vpath vi = [] then None else Some vi.vpath);
                           nli = (if local then None else match vi.origin with `User _ -> None | `Prelude | `Import _ -> Some vi);
                           lemma = (not local) && List.mem Nli.Lemma vi.attrs })
      | None when path0 = [] && List.mem id.name [ "%forall"; "%exists"; "%sum" ] ->
          (* the quantifier sugar (Core_parse): [(-> (-> a bool) (list a) bool)], [int] for a sum;
             a predicate form, never a program value *)
          if not ctx.st.in_pred then
            report ctx
              (Diag.make ~code:"type/unbound" ~span:e.loc ~path:e.path
                 ~fixes:[ hint "write the quantifier in a refinement, requires, ensures, assert, assume or pred" ]
                 (Printf.sprintf "`%s` is a quantifier of the predicate grammar, not a program value" (String.sub id.name 1 (String.length id.name - 1))));
          let a = fresh ctx in
          let r = if id.name = "%sum" then Ty.int_ else Ty.bool_ in
          node (Ty.arrows [ Ty.arrows [ a ] r; Ty.list_ a ] r) (Var { ml = id.name; path = []; pure = true; def = None; nli = None; lemma = false })
      | None when ctx.st.in_pred && pred_lookup ctx path0 id.name <> None ->
          node (Option.get (pred_lookup ctx path0 id.name)) (Var { ml = id.name; path = path0; pure = false; def = None; nli = None; lemma = false })
      | None ->
          let s = unbound_value ctx e path0 id.name in
          node s (Var { ml = id.name; path = path0; pure = false; def = None; nli = None; lemma = false }))
  | ECtor (path, name, args) -> ctor ctx e path name args want
  | EApp (f, args) -> app ctx e f args want
  | ELabel (_, x) ->
      (* [ELabel] only appears directly inside application arguments (Core_parse); [app] consumes it *)
      report ctx
        (Diag.make ~code:"parse/bad-form" ~span:e.loc ~path:e.path
           ~fixes:[ hint "write the label inside the call: (f ~x:e)" ]
           "a label labels an argument; write it inside the call: (f ~x:e)");
      elab ctx x want
  | EList es ->
      let el = fresh ctx in
      let tes = List.map (fun (x : Ast.expr) -> join_check ctx x el) es in
      node (Ty.list_ el) (List tes)
  | ETuple es ->
      let tes = List.map (infer_expr ctx) es in
      node (Ty.TTuple (List.map (fun (t : Tast.expr) -> t.ty) tes)) (Tuple tes)
  | ERecord fs -> record ctx e fs want
  | EUpdate (r, fs) -> (
      let tr = infer_expr ctx r in
      let qual = label_path_s ctx ~loc:e.loc ~path:e.path (List.map (fun ((f : ident), _) -> f.name) fs) in
      let written0 = match fs with (f0, _) :: _ -> f0.name | [] -> "" in
      let fs = List.map (fun (f, x) -> (unqualify f, x)) fs in
      match fs with
      | [] -> node tr.ty (Update (tr, [], qual))
      | _ :: _ -> (
          match first_field ~qual ctx (List.map fst fs) with
          | None ->
              no_field ctx ~loc:e.loc ~path:e.path written0;
              let tfs = List.map (fun ((f : ident), x) -> (f.name, infer_expr ctx x)) fs in
              node (sentinel ctx) (Update (tr, tfs, qual))
          | Some fi ->
              private_ctor ctx ~loc:e.loc ~path:e.path fi.ftype_name fi.fprivate;
              let rty, _, ftys = inst_fields ~qual ctx fi fi.all_fields in
              let tr = expect ctx r tr rty in
              let unknown = ref [] and seen = ref [] in
              let tfs =
                List.mapi
                  (fun i ((f : ident), x) ->
                    (* a label listed twice, compared unqualified *)
                    if List.mem f.name !seen then missing_field ctx ~loc:e.loc ~path:e.path (Printf.sprintf "field %s is listed twice" f.name);
                    seen := f.name :: !seen;
                    match List.assoc_opt f.name ftys with
                    | Some t -> (f.name, check_expr ctx x t)
                    | None ->
                        unknown := (f.name, i) :: !unknown;
                        (f.name, infer_expr ctx x))
                  fs
              in
              if !unknown <> [] then
                unknown_fields ctx ~loc:e.loc ~path:e.path ~fi ~key_path:(fun i -> e.path @ [ 2 + (2 * i) ]) (List.rev !unknown);
              node rty (Update (tr, tfs, qual))))
  | EField (r, f) -> (
      let tr = infer_expr ctx r in
      let qual, _ = Env.split_label f.name in
      let written = f.name in
      let f = unqualify f in
      (* the receiver's record type when already known, and its module's own field [f] *)
      let recv_field =
        match Ty.repr tr.ty with
        | TCon (p, _) when p.modpath <> [] && qual = [] -> (
            match Env.lookup_field_in ctx.env p.modpath f.name with
            | Some g -> ( match Ty.repr g.frecord with TCon (q, _) when q = p -> Some (p, g) | _ -> None)
            | None -> None)
        | _ -> None
      in
      let recv_text = match r.e with EVar ([], id) -> id.name | _ -> "e" in
      let qualified_fix (p : Ty.path) =
        let l = String.concat "." (p.modpath @ [ f.name ]) in
        replace_fix ctx ~applicability:Maybe ~path:(e.path @ [ 2 ]) (Printf.sprintf "write (. %s %s)" recv_text l) l
      in
      match Env.lookup_field_in ctx.env qual f.name with
      | Some fi when (match recv_field with Some (p, _) -> (match Ty.repr fi.frecord with TCon (q, _) -> q <> p | _ -> false) | None -> false) ->
          (* the label resolves to another record's field, which shadows the receiver's *)
          let p = match recv_field with Some (p, _) -> p | None -> assert false in
          let q = match Ty.repr fi.frecord with TCon (q, _) -> q | _ -> assert false in
          let line = match Hashtbl.find_opt ctx.st.type_sites (Ty.path_to_string q) with Some (sp, _) -> Printf.sprintf " (line %d)" sp.start.line | None -> "" in
          report ctx
            (Diag.make ~code:"type/mismatch" ~span:e.loc ~path:e.path ~env:(env_excerpt ctx)
               ~expected:(Ty.path_to_string q) ~actual:(Ty.path_to_string p) ~fixes:[ qualified_fix p ]
               (Printf.sprintf "`%s` here is `%s`'s field%s, which shadows `%s`'s `%s`" f.name (Ty.path_to_string q) line
                  (Ty.path_to_string p) f.name));
          node (sentinel ctx) (Field (tr, f.name, false, qual))
      | None when recv_field <> None && not (declared_later ctx "f" written) ->
          (* the receiver's module declares [f], but it is not in scope *)
          let p = match recv_field with Some (p, _) -> p | None -> assert false in
          let m = String.concat "." p.modpath in
          missing_field ctx ~loc:e.loc ~path:e.path ~fixes:[ qualified_fix p ]
            (Printf.sprintf "`%s`'s field `%s` is not in scope: write (. %s %s.%s) or (open %s)" (Ty.path_to_string p) f.name recv_text m f.name m);
          node (sentinel ctx) (Field (tr, f.name, false, qual))
      | None ->
          let where = match Ty.repr tr.ty with TCon (p, _) -> "type " ^ Ty.path_to_string p | _ -> "any record type in scope" in
          let abstract =
            match Ty.repr tr.ty with
            | TCon (p, _) -> (
                match type_home ctx p with
                | Some (m, d) -> d.tdef = `Abstract && not (in_prelude m ctx.env.prelude_env)
                | None -> false)
            | _ -> false
          in
          if declared_later ctx "f" written then later_diag ctx ~loc:e.loc ~path:e.path ~kind:"f" ~key:written written
          else if abstract then
            (* a signature hid the record's fields: the name is not in scope (03 §2.4) *)
            report ctx
              (Diag.make ~code:"type/unbound" ~span:e.loc ~path:e.path
                 ~fixes:[ hint (Printf.sprintf "use a function the module of %s exports" where) ]
                 (Printf.sprintf "%s is abstract outside its module; it has no visible fields"
                    (match Ty.repr tr.ty with TCon (p, _) -> Ty.path_to_string p | _ -> where)))
          else if not (has_sentinel ctx tr.ty) then
            missing_field ctx ~loc:e.loc ~path:e.path (Printf.sprintf "no field %s in %s" written where);
          node (sentinel ctx) (Field (tr, f.name, false, qual))
      | Some fi ->
          let rty, fty, _ = inst_fields ~qual ctx fi [] in
          let tr = expect ctx r tr rty in
          node fty (Field (tr, f.name, fi.fmutable, qual)))
  | ELambda (ps, pls, body) ->
      let tbl = ref [] in
      ctx.st.here <- (e.loc, e.path);
      (* [params] hold the payload type [T] of each parameter (a [?x : T] too); the body sees an
         optional parameter as [(option T)] *)
      let params =
        List.map
          (fun ((id : ident), ann) ->
            (id, match ann with Some t -> resolve_in ctx tbl ~mode:`Local ~loc:e.loc ~path:e.path t | None -> fresh ctx))
          ps
      in
      let lbls = List.map ty_lbl pls in
      unerasable ctx ~loc:e.loc ~path:e.path pls;
      (* push an expected arrow type into the parameters and the body *)
      let body_want =
        match want with
        | None -> None
        | Some w ->
            let rec go cur = function
              | [] -> Some cur
              | (_, pt) :: rest -> (
                  (* under a GADT equation the expected type may be a constant whose image is the
                     arrow: expanded, so the parameters get the arrow's types *)
                  match Ty.expand cur with
                  | TArrow (_, a, r) when unifiable a pt -> (
                      (* unifiable first: a failure here is reported by the final check, never poisoned *)
                      match unify_res ctx ~expected:a ~actual:pt with Ok () -> go r rest | Error _ -> None)
                  | _ -> None)
            in
            go w params
      in
      let bparams = List.map2 (fun (id, t) l -> (id, body_ty l t)) params pls in
      let env = List.fold_left (fun env ((id : ident), t) -> if id.name = "()" then env else Env.bind_local env id t) ctx.env bparams in
      let tb = elab { ctx with env } body body_want in
      node (Ty.larrows (List.combine lbls (List.map snd params)) tb.ty) (Lambda (List.map (fun (id, t) -> (local_ml id, t)) bparams, tb))
  | ELet (binds, body) ->
      let ctx', tbinds =
        List.fold_left
          (fun (c, acc) (p, x) ->
            let gen = nonexpansive c x in
            let inner = if gen then { c with level = c.level + 1 } else c in
            let tx = infer_expr inner x in
            let tp, bs = check_pat inner ~loc:x.loc ~path:x.path p tx.ty in
            if gen then record_gen c tx (gen_ids c.level tx.ty);
            let env =
              List.fold_left
                (fun env (id, t) ->
                  if gen then Env.bind_local_scheme env id (Ty.generalize c.level t) else Env.bind_local env id t)
                c.env bs
            in
            ({ c with env }, (tp, tx) :: acc))
          (ctx, []) binds
      in
      let tb = elab ctx' body want in
      mk e tb.ty (Let (List.rev tbinds, tb))
  | ELetQ (binds, body) ->
      (* 03 §6.1, 11 §1.2: one error row for the whole let?, the union of the operands' rows and
         the body's. Under a closed expected row (an annotation) that row is the let?'s; otherwise
         a fresh open row grows by unification. A closed operand row is never unified with it (that
         would close the let?'s row): its tags are added and the let?'s row is recorded as the
         operand's tentative coercion target, kept by [finalize] only when strictly larger. *)
      let want_row = match Option.bind want (fun w -> result_row (Ty.expand w)) with Some (_, r) when row_closed r -> Some r | _ -> None in
      let err = match want_row with Some r -> Ty.TRow r | None -> fresh ctx in
      let as_row () =
        match Ty.repr err with
        | Ty.TVar _ -> ignore (unify_res ctx ~expected:err ~actual:(Ty.TRow (Ty.fresh_row ctx.level)))
        | _ -> ()
      in
      (* the operand [x] (node of type (result _ ei)) joins the let?'s row; its coercion target *)
      let operand c (x : Ast.expr) ei : Ty.row option =
        let join actual = ignore (unify_at c ~loc:x.loc ~path:x.path ~expected:err ~actual) in
        match Ty.repr ei with
        | Ty.TRow r when row_closed r && not (has_sentinel c ei) -> (
            as_row ();
            match Ty.repr err with
            | Ty.TRow er when row_closed er ->
                if (try Ty.subsumes_row ~sub:r ~sup:er with _ -> false) then Some er else (join ei; None)
            | Ty.TRow er ->
                if unify_at c ~loc:x.loc ~path:x.path ~expected:err
                     ~actual:(Ty.TRow { tags = (resolved_row r).tags; rest = Ty.fresh_rest c.level })
                then Some er
                else None
            | _ -> join ei; None)
        | _ -> join ei; None
      in
      let ctx', tbinds =
        List.fold_left
          (fun (c, acc) (p, x) ->
            let a = fresh c and ei = fresh c in
            let tx = check_expr c x (Ty.result_ a ei) in
            let target = operand c x ei in
            let tp, bs = check_pat c ~loc:x.loc ~path:x.path p a in
            let env = List.fold_left (fun env (id, t) -> Env.bind_local env id t) c.env bs in
            ({ c with env }, (tp, tx, target) :: acc))
          (ctx, []) binds
      in
      let b = fresh ctx in
      let tb =
        match want_row with
        | Some _ -> check_expr ctx' body (Ty.result_ b err)
        | None -> (
            let eb = fresh ctx in
            let tb = check_expr ctx' body (Ty.result_ b eb) in
            match operand ctx' body eb with
            | Some er -> { tb with e = Coerce (tb, er); ty = Ty.result_ b err }
            | None -> tb)
      in
      let rty = Ty.result_ b err in
      let row = match err_row err with Some r -> r | None -> Ty.fresh_row ctx.level in
      node rty (LetQ { binds = List.rev tbinds; body = tb; row })
  | ELetrec (fns, body) ->
      let inner = { ctx with level = ctx.level + 1 } in
      (* each member is a labelled arrow while the bodies are typed (OCaml's
         [type_approx]): a recursive call then resolves labels, order and optionals against it,
         not as an unknown callee. Its components are fresh; the lambda unifies them *)
      let fvars =
        List.map
          (fun ((id : ident), ps, pls, _) ->
            let fv = fresh inner in
            if List.exists (fun l -> ty_lbl l <> Ty.Nolabel) pls && List.compare_lengths ps pls = 0 then
              ignore (unify_res inner ~expected:(Ty.larrows (List.map (fun l -> (ty_lbl l, fresh inner)) pls) (fresh inner)) ~actual:fv);
            (id, fv))
          fns
      in
      let env_rec = List.fold_left (fun env (id, t) -> Env.bind_local env id t) ctx.env fvars in
      let tfns =
        List.map2
          (fun ((id : ident), ps, pls, (b : Ast.expr)) (_, fv) ->
            let lam : Ast.expr = { e = ELambda (ps, pls, b); loc = b.loc; path = b.path } in
            match elab { inner with env = env_rec } lam (Some fv) with
            | { e = Lambda (params, tb); _ } -> (local_ml id, params, List.map ty_lbl pls, tb)
            | other -> (local_ml id, [], [], other))
          fns fvars
      in
      List.iter2 (fun (_, _, _, (tb : Tast.expr)) (_, t) -> record_gen ctx tb (gen_ids ctx.level t)) tfns fvars;
      let env =
        List.fold_left (fun env (id, t) -> Env.bind_local_scheme env id (Ty.generalize ctx.level t)) ctx.env fvars
      in
      let tb = elab { ctx with env } body want in
      mk e tb.ty (Letrec (tfns, tb))
  | EIf (c, a, b) ->
      let tc = check_expr ctx c Ty.bool_ in
      let ta = elab ctx a want in
      let tb = if want = None then join_check ctx b ta.ty else check_expr ctx b ta.ty in
      mk e ta.ty (If (tc, ta, tb))
  | EMatch (s, clauses) ->
      (* an erroneous scrutinee type or pattern makes the pattern space unreliable: no Exhaust check *)
      let ts = infer_expr ctx s in
      let pat_errors = ref (has_sentinel ctx ts.ty) in
      (* the match's type; a sentinel once an arm-local type escaped, so that later arms
         do not cascade *)
      let res = ref (match want with Some t -> t | None -> fresh ctx) in
      (* row subtraction (03 §6.1): an (Error x) catch-all binds x to the scrutinee's closed row
         minus the tags fully handled by earlier unguarded (Error C ...) arms; on an open row it
         binds the whole row *)
      let handled = ref [] in
      (* GADT outcomes: the first not-abstract refinement of the match (reported alone,
         the match's other GADT judgements and its Exhaust check are then unreliable), the
         impossible arms (0-based, with their diagnostic), the impossible alternatives of possible
         arms, and whether some arm refined a GADT constructor pattern so far *)
      let not_abstract = ref None and impossible = ref [] and alt_imps = ref [] and gadt_seen = ref false in
      let tcls =
        List.mapi
          (fun i (c : Ast.clause) ->
            (* the arm's GADT equations hold in its pattern's later siblings, guard and body only *)
            Ty.with_equations !Ty.equations @@ fun () ->
            let eqs0 = !Ty.equations in
            let gadt = { cells = []; outcome = `Ok; owners = []; alt_imps = []; refined = false; split_or = false; guarded = c.guard <> None } in
            let closed_scrut =
              match result_row ts.ty with Some (_, r) when row_closed r -> Some (resolved_row r) | _ -> None
            in
            let n0 = error_count ctx in
            let (tp, bs), remaining_row =
              match (c.cpat, closed_scrut) with
              | PCtor ([], "Error", [ PVar id ]), Some r ->
                  let names = Exhaust.remaining_tags r ~handled:!handled in
                  let rem = List.filter (fun (n, _) -> List.mem n names) r.tags in
                  ((Tast.PCtor ("Error", [ Tast.PVar (local_ml id) ], false, [], None), [ (id, closed_row rem) ]), Some names)
              | _ -> (check_pat ctx ~gadt ~loc:e.loc ~path:e.path c.cpat ts.ty, None)
            in
            (* the arm-local constants, each with the constructor whose pattern made it *)
            let arm_locals =
              if gadt.cells = [] then []
              else
                let ps = Gadt.skolemize gadt.cells in
                List.filter_map
                  (fun p ->
                    List.find_map
                      (fun (r, owner) -> match Ty.repr (Ty.TVar r) with Ty.TCon (q, []) when q = p -> Some (p, owner) | _ -> None)
                      gadt.owners)
                  ps
            in
            if gadt.refined then gadt_seen := true;
            if arm_locals <> [] then ctx.st.arm_owner <- arm_locals @ ctx.st.arm_owner;
            if error_count ctx > n0 then pat_errors := true;
            let ended () = ctx.st.ended_eqs <- ctx.st.ended_eqs @ List.filteri (fun k _ -> k >= List.length eqs0) !Ty.equations in
            match gadt.outcome with
            | `Impossible (name, st, rt) ->
                (* never reaches emission (OCaml rejects it): its guard and body are not checked *)
                let r, sc = match Ty.to_strings [ rt; st ] with [ r; sc ] -> (r, sc) | _ -> ("", "") in
                impossible :=
                  ( i,
                    Diag.make ~code:"total/redundant-arm" ~span:c.cloc ~path:c.cpath
                      ~fixes:
                        [ { title = "delete the arm"; applicability = Machine; kind = None; cls = Local;
                            edits = [ Delete { file = ctx.st.file; path = c.cpath } ] } ]
                      (Printf.sprintf "arm %d is impossible: `%s` builds %s, not %s" (i + 1) name r sc) )
                  :: !impossible;
                let body : Tast.expr = { e = Unreachable; ty = !res; loc = c.body.loc; path = c.body.path } in
                { Tast.pat = tp; guard = None; body; remaining_row; split_or = gadt.split_or }
            | (`Ok | `Not_abstract _) as o ->
                let na = match o with `Not_abstract x -> Some x | `Ok -> None in
                Option.iter
                  (fun x -> if !not_abstract = None then not_abstract := Some (not_abstract_diag ~names:ctx.st.written_tvs ~scrut:(s, ts.ty) c x))
                  na;
                List.iter
                  (fun (k, name, st, rt) ->
                    let r, sc = match Ty.to_strings [ rt; st ] with [ r; sc ] -> (r, sc) | _ -> ("", "") in
                    alt_imps :=
                      Diag.make ~code:"total/redundant-arm" ~span:c.cloc ~path:c.cpath
                        ~fixes:[ hint "delete the alternative" ]
                        (Printf.sprintf "alternative %d of arm %d is impossible: `%s` builds %s, not %s" k (i + 1) name r sc)
                      :: !alt_imps)
                  gadt.alt_imps;
                if c.guard = None then Option.iter (fun t -> handled := t :: !handled) (Exhaust.handled_tag tp);
                let env = List.fold_left (fun env (id, t) -> Env.bind_local env id t) ctx.env bs in
                let cc = { ctx with env } in
                let guard = Option.map (fun g -> check_expr cc g Ty.bool_) c.guard in
                (* a not-abstract arm's body is checked on its own: joining it would bind the index
                   (its Tast is never emitted: the diagnostic is an error, which blocks emission) *)
                let body =
                  if na <> None then check_expr cc c.body (fresh ctx)
                  else if want = None then
                    (* no principality check: the first arm fixes the type; a later arm of
                       a GADT match that disagrees is told to annotate the match *)
                    let hint = if i > 0 && !gadt_seen then Some "annotate the match, (: (match ..) T)" else None in
                    join_check ?hint cc c.body !res
                  else check_expr cc c.body !res
                in
                (* type/escape: at arm exit neither the match's type nor an enclosing
                   local may mention one of the arm's arm-local constants *)
                (* (not in a not-abstract arm: its diagnostic is the match's only one; nor again for
                   a constant already reported through a row payload in the body) *)
                (if arm_locals <> [] && na = None then
                   let ps = List.map fst arm_locals in
                   let escape p what =
                     let n = Ty.path_to_string p and owner = List.assoc p arm_locals in
                     if not (List.mem p ctx.st.payload_escaped) then
                     report ctx
                       (Diag.make ~code:"type/escape" ~span:c.body.loc ~path:c.body.path
                          ~fixes:[ hint (Printf.sprintf "keep values whose type mentions `%s` inside the `%s` arm" n owner) ]
                          (Printf.sprintf "%s would mention `%s`, which exists only inside the `%s` arm" what n owner));
                     res := sentinel ctx
                   in
                   match if has_sentinel ctx !res then None else Gadt.escapes ps !res with
                   | Some p -> escape p "this match's type"
                   | None -> (
                       match
                         List.find_map
                           (fun (x, t) -> Option.map (fun p -> (x, p)) (Gadt.escapes ps t))
                           (Env.local_types ctx.env)
                       with
                       | Some (x, p) -> escape p (Printf.sprintf "`%s`'s type" x)
                       | None -> ()));
                ended ();
                { Tast.pat = tp; guard; body; remaining_row; split_or = gadt.split_or })
          clauses
      in
      let impossible =
        match !not_abstract with
        | Some d ->
            report ctx d;
            pat_errors := true;
            []
        | None ->
            let imp = List.rev !impossible in
            List.iter (fun (_, d) -> report ctx d) imp;
            List.iter (report ctx) (List.rev !alt_imps);
            List.map fst imp
      in
      (if not !pat_errors then
         let last_arm_path = match List.rev clauses with (c : Ast.clause) :: _ -> c.cpath | [] -> s.path in
         (* the equations in force at the match (an enclosing arm's), captured now: a pending check
            runs after that arm has ended *)
         let eqs = !Ty.equations in
         let check () =
           List.iter (report ctx)
             (Exhaust.check ctx.env ~impossible ~eqs ~scrutinee:ts.ty
                (List.map (fun (c : Tast.clause) -> (c.pat, c.guard <> None)) tcls)
                ~loc:e.loc ~path:e.path ~last_arm_path
                ~arms:(List.map (fun (c : Ast.clause) -> (c.cloc, c.cpath)) clauses)
                ~decl_site:(fun p -> Hashtbl.find_opt ctx.st.type_sites (Ty.path_to_string p)))
         in
         (* an open row can still grow later in the definition: judge the match once it is closed *)
         if has_open_row ts.ty then ctx.st.pending <- check :: ctx.st.pending else check ());
      mk e !res (Match (ts, tcls))
  | EDo es ->
      let rec go = function
        | [] -> []
        | [ x ] -> [ elab ctx x want ]
        | x :: rest ->
            let tx = check_expr ctx x Ty.unit_ in
            tx :: go rest
      in
      let tes = go es in
      let ty = match List.rev tes with (last : Tast.expr) :: _ -> last.ty | [] -> Ty.unit_ in
      mk e ty (Do tes)
  | EAnnot (x, t) ->
      ctx.st.here <- (e.loc, e.path);
      let ty = resolve_in ctx (ref []) ~mode:`Local ~loc:e.loc ~path:e.path t in
      let tx = check_expr ctx x ty in
      ctx.st.annots <- ((tx.loc, tx.path), t) :: ctx.st.annots;
      finish ctx e { tx with ty } want
  | ESet ({ e = EField (r, f); _ }, v) -> (
      let tr = infer_expr ctx r in
      let qual, _ = Env.split_label f.name in
      let written = f.name in
      let f = unqualify f in
      match Env.lookup_field_in ctx.env qual f.name with
      | None ->
          no_field ctx ~loc:e.loc ~path:e.path written;
          let tv = infer_expr ctx v in
          node Ty.unit_ (SetField (tr, f.name, tv, qual))
      | Some fi ->
          (* assigning a field updates the record: refused outside the owner of a private type *)
          private_ctor ctx ~loc:e.loc ~path:e.path fi.ftype_name fi.fprivate;
          let rty, fty, _ = inst_fields ~qual ctx fi [] in
          let tr = expect ctx r tr rty in
          if not fi.fmutable then
            report ctx
              (Diag.make ~code:"type/mismatch" ~span:e.loc ~path:e.path ~env:(env_excerpt ctx)
                 ~fixes:
                   [ hint
                       (Printf.sprintf "declare the field as (mutable %s : %s) in type %s" f.name (Ty.to_string fty)
                          fi.ftype_name) ]
                 (Printf.sprintf "field %s is not mutable" f.name));
          let tv = check_expr ctx v fty in
          node Ty.unit_ (SetField (tr, f.name, tv, qual)))
  | ESet (l, v) ->
      let a = fresh ctx in
      let tl = check_expr ctx l (Ty.ref_ a) in
      let tv = check_expr ctx v a in
      node Ty.unit_ (Set (tl, tv))
  | EDeref x ->
      let a = fresh ctx in
      let tx = check_expr ctx x (Ty.ref_ a) in
      node a (Deref tx)
  | ERef x ->
      let tx = infer_expr ctx x in
      node (Ty.ref_ tx.ty) (Ref tx)
  | ETodo m ->
      report ctx
        (Diag.make ~code:"total/todo" ~span:e.loc ~path:e.path
           ~fixes:[ hint "replace the (todo ...) with an implementation" ]
           (Printf.sprintf "todo: %s" m));
      let ty = match want with Some t -> t | None -> fresh ctx in
      note_produced ctx ty;
      mk e ty (Todo m)
  | EUnreachable ->
      let ty = match want with Some t -> t | None -> fresh ctx in
      note_produced ctx ty;
      mk e ty Unreachable
  | EAssert p | EAssume p -> (
      let is_assert = match e.e with EAssert _ -> true | _ -> false in
      match Core_parse.expr p with
      | Ok pe ->
          let saved = ctx.st.in_pred in
          ctx.st.in_pred <- true;
          let tp = Fun.protect ~finally:(fun () -> ctx.st.in_pred <- saved) (fun () -> check_expr ctx pe Ty.bool_) in
          node Ty.unit_ (if is_assert then Assert (tp, p) else Assume tp)
      | Error ds ->
          List.iter (report ctx) ds;
          node Ty.unit_ (Lit LUnit))
  | EParallel (pool, binds, body) ->
      (* 07 §6: the pool is a Par.pool; every branch is typed in the outer scope (the branches run in
         parallel, so none sees another's name); the names are bound in the body only *)
      let tpool = check_expr ctx pool (Ty.TCon ({ modpath = [ "Par" ]; name = "pool" }, [])) in
      let tbinds = List.map (fun ((id : ident), x) -> (id, infer_expr ctx x)) binds in
      let env = List.fold_left (fun env ((id : ident), (tx : Tast.expr)) -> Env.bind_local env id tx.ty) ctx.env tbinds in
      let tb = elab { ctx with env } body want in
      mk e tb.ty
        (Parallel { pool = tpool; binds = List.map (fun ((id : ident), tx) -> (local_ml id, tx)) tbinds; body = tb })
  | EUnsafeSendable (x, r) ->
      let tx = elab ctx x want in
      mk e tx.ty (Unsafe (tx, r))

and ctor ctx (e : Ast.expr) path name args want =
  let node ty d = finish ctx e (mk e ty d) want in
  if is_error_row_tag ctx path name args then (
    (* (Error (C args)) with C not a declared constructor: a row tag (03 §6.1) *)
    match args with
    | [ ({ e = ECtor (_, c, cargs); _ } as inner) ] ->
        let tinner, row = row_of_error_ctor ctx inner c cargs in
        node (Ty.result_ (fresh ctx) (Ty.TRow row)) (Ctor { ml = name; path; args = [ tinner ]; row_tag = false; fields = None })
    | _ -> assert false)
  else if self_qualified ctx ~loc:e.loc ~path:e.path path name then (
    let targs = List.map (infer_expr ctx) args in
    node (sentinel ctx) (Ctor { ml = name; path; args = targs; row_tag = false; fields = None }))
  else
    match Env.lookup_ctor ctx.env path name with
    | None ->
        unbound_ctor ctx ~loc:e.loc ~path:e.path path name;
        let targs = List.map (infer_expr ctx) args in
        node (sentinel ctx) (Ctor { ml = name; path; args = targs; row_tag = false; fields = None })
    | Some ({ cfields = Some names; _ } as ci) -> inline_ctor ctx e path name ci names args want
    | Some ci ->
        private_ctor ctx ~loc:e.loc ~path:e.path name ci.cprivate;
        let res, cargs = inst_ctor ctx ci in
        let n = List.length args and k = List.length cargs in
        if n <> k then
          report ctx
            (Diag.make ~code:"type/arity" ~span:e.loc ~path:e.path
               ~fixes:[ hint (Printf.sprintf "apply %s to exactly %d argument%s" name k (if k = 1 then "" else "s")) ]
               (Printf.sprintf "constructor %s takes %d argument%s, %d given" name k (if k = 1 then "" else "s") n));
        let rec go args tys =
          match (args, tys) with
          | a :: ar, t :: tr -> check_expr ctx a t :: go ar tr
          | ar, [] -> List.map (infer_expr ctx) ar
          | [], _ -> []
        in
        let targs = go args cargs in
        (* (Error e) with e a row value forwards e's row (03 §6.1) *)
        (match (path, name, targs) with [], "Error", [ ta ] -> note_produced ctx ta.ty | _ -> ());
        node res (Ctor { ml = name; path = ctor_emit_path path name ci; args = targs; row_tag = false; fields = None })

(* [(C {f e ..})], C an inline record constructor: the record expression checked against C's
   fields as a record's (the record diagnostics apply); the node's arguments are the field values in
   declaration order, [fields] the order written. Any other payload is type/inline-record. *)
and inline_ctor ctx (e : Ast.expr) path name (ci : Env.ctor_info) names args want =
  let node ty d = finish ctx e (mk e ty d) want in
  private_ctor ctx ~loc:e.loc ~path:e.path name ci.cprivate;
  let res, cargs = inst_ctor ctx ci in
  let emit_path = ctor_emit_path path name ci in
  match args with
  | [ ({ e = ERecord fs; _ } as r) ] ->
      let ftys = List.combine names cargs in
      let tfs = record_fields ctx r fs ~fi:(inline_fi ci names) ~ftys ~what:(inline_owner name) ~owner:(inline_owner name) in
      let index n = List.find_index (String.equal n) names in
      (* the first listing of each declared field, in the order written (a repeat or an unknown
         field is already reported) *)
      let written =
        List.fold_left
          (fun acc (n, x) -> match index n with Some i when not (List.mem_assoc n acc) -> acc @ [ (n, (i, x)) ] | _ -> acc)
          [] tfs
      in
      let targs =
        List.map2
          (fun n t -> match List.assoc_opt n written with Some (_, x) -> x | None -> mk r t Unreachable)
          names cargs
      in
      node res
        (Ctor { ml = name; path = emit_path; args = targs; row_tag = false; fields = Some (List.map (fun (n, (i, _)) -> (n, i)) written) })
  | _ ->
      inline_refused ctx ~loc:e.loc ~path:e.path name names;
      let targs = List.map (infer_expr ctx) args in
      node res (Ctor { ml = name; path = emit_path; args = targs; row_tag = false; fields = None })

(* The path a constructor is emitted under: a constructor of a shimmed prelude (.nli) type is
   recorded under its defining prelude module, whatever was written (unqualified after an [open], or
   a partial path), so that the emitter spells it by the shim. Others keep the
   written path. *)
and ctor_emit_path qp name (ci : Env.ctor_info) =
  match Ty.repr ci.cresult with
  | Ty.TCon ({ modpath = _ :: _ as mp; name = tn }, _) -> (
      let rec find (m : Env.modenv) = function
        | [] -> Some m
        | s :: r -> Option.bind (Hashtbl.find_opt m.modules s) (fun m -> find m r)
      in
      match find (Env.prelude ()) mp with
      | Some m -> (
          match (Hashtbl.find_opt m.ctors name, Hashtbl.find_opt m.types tn) with
          | Some c, Some { Env.tshim = Some _; _ } when c == ci -> mp
          | _ -> qp)
      | None -> qp)
  | _ -> qp

(* [(C args)] directly under [Error], C a row tag: the tag node and its open row [{C}+ρ]. *)
and row_of_error_ctor ctx (inner : Ast.expr) c cargs : Tast.expr * Ty.row =
  let targs = List.map (infer_expr ctx) cargs in
  let p = payload_of (List.map (fun (t : Tast.expr) -> t.ty) targs) in
  tag_use ctx ~loc:inner.loc ~path:inner.path c p;
  ctx.st.produced <- c :: ctx.st.produced;
  let row = { Ty.tags = [ (c, p) ]; rest = Ty.fresh_rest ctx.level } in
  (mk inner (Ty.TRow row) (Ctor { ml = c; path = []; args = targs; row_tag = true; fields = None }), row)

(* An application: OCaml 5.2's [type_application] rules against the
   callee's spine, producing the canonical [App]: the arguments in the callee's parameter
   order, consuming a prefix of its spine, an optional parameter's argument option-level ([Omit],
   [Some e] from [~x:e], [e] from [?x:e]). A consumption that is not a prefix is eta-expanded. *)
and app ctx (e : Ast.expr) (f : Ast.expr) args want =
  let node ty d = finish ctx e (mk e ty d) want in
  let prelude_op =
    match f.e with
    | EVar ([], id) when not (Env.is_local ctx.env id) -> (
        match Env.lookup_value ctx.env id [] with Some { origin = `Prelude; _ } -> Some id.name | _ -> None)
    | _ -> None
  in
  let arity_diag ?(fixes = []) msg =
    let fixes = if fixes = [] then [ hint "add or drop arguments" ] else fixes in
    report ctx (Diag.make ~code:"type/arity" ~span:e.loc ~path:e.path ~env:(env_excerpt ctx) ~fixes msg)
  in
  match (prelude_op, args) with
  | Some (("and" | "or") as op), _ ->
      let tf = infer_expr ctx f in
      if List.length args < 2 then
        arity_diag (Printf.sprintf "%s takes at least 2 arguments, %d given" op (List.length args));
      let targs = List.map (fun a -> check_expr ctx a Ty.bool_) args in
      node Ty.bool_ (App ({ tf with ty = Ty.arrows (List.map (fun _ -> Ty.bool_) args) Ty.bool_ }, targs))
  | Some "-", [ a ] when (match a.e with ELabel _ -> false | _ -> true) ->
      let fixes =
        match node_text ctx a.loc with
        | Some txt -> [ replace_fix ctx ~applicability:Machine ~path:e.path "use (neg a)" (Printf.sprintf "(neg %s)" txt) ]
        | None -> [ hint "unary minus is (neg a)" ]
      in
      arity_diag ~fixes "- takes 2 arguments, 1 given; unary minus is (neg a)";
      let ta = check_expr ctx a Ty.int_ in
      let neg = { (mk f (Ty.arrows [ Ty.int_ ] Ty.int_) (Var { ml = "neg"; path = []; pure = true; def = None; nli = None; lemma = false })) with path = f.path } in
      node Ty.int_ (App (neg, [ ta ]))
  | _ -> (
      let tf = infer_expr ctx f in
      let fname = match f.e with EVar (p, id) -> qual p id.name | _ -> "the function" in
      let who = match f.e with EVar _ -> "`" ^ fname ^ "`" | _ -> fname in
      (* the written arguments, in order: label as written, expression *)
      let written =
        Array.of_list
          (List.map
             (fun (a : Ast.expr) ->
               match a.e with
               | ELabel (ALabelled x, v) -> (Ty.Labelled x, v, a)
               | ELabel (AOptional x, v) -> (Ty.Optional x, v, a)
               | _ -> (Ty.Nolabel, a, a))
             args)
      in
      let n = Array.length written in
      let infer_all () = Array.to_list (Array.map (fun (_, v, _) -> infer_expr ctx v) written) in
      match Ty.repr tf.ty with
      | _ when n = 0 -> node tf.ty (App (tf, []))
      | TVar r when is_sentinel_cell ctx r -> node (sentinel ctx) (App (tf, infer_all ()))
      | TVar _ ->
          (* rule 6, an unknown callee: an arrow of the arguments in written order with their
             written labels; already canonical *)
          let comps = Array.to_list (Array.map (fun (l, _, _) -> (l, fresh ctx)) written) in
          let r = fresh ctx in
          ignore (unify_res ctx ~expected:(Ty.larrows comps r) ~actual:tf.ty);
          let targs =
            List.map2
              (fun (l, v, _) (_, p) -> match l with Ty.Optional _ -> check_expr ctx v (Ty.option_ p) | _ -> check_expr ctx v p)
              (Array.to_list written) comps
          in
          node r (App (tf, targs))
      | cur when (match spine cur with [], _ -> true | _ -> false) ->
          let tas = infer_all () in
          let r = fresh ctx in
          let expected = Ty.arrows (List.map (fun (t : Tast.expr) -> t.ty) tas) r in
          if not (has_sentinel ctx cur) then
            report ctx
              (Diag.make ~code:"type/mismatch" ~span:f.loc ~path:f.path ~env:(env_excerpt ctx)
                 ~expected:(Ty.to_string expected) ~actual:(Ty.to_string cur)
                 ~fixes:[ hint (Printf.sprintf "call a function, or drop the arguments of %s" fname) ]
                 (Printf.sprintf "%s is not a function: it has type %s" fname (Ty.to_string cur)));
          node (sentinel ctx) (App (tf, tas))
      | cur ->
          let ps, res = spine cur in
          let ps = Array.of_list ps in
          let np = Array.length ps in
          (* what fills each spine parameter: a written argument (its index), nothing (an erased
             optional), or not yet anything (unmatched) *)
          let slot = Array.make np `Free in
          let label_err = ref false in
          let unknown_label (a : Ast.expr) msg =
            label_err := true;
            report ctx
              (Diag.make ~code:"type/unknown-label" ~span:a.loc ~path:a.path ~env:(env_excerpt ctx)
                 ~fixes:[ hint "write a label the function has, or pass the argument without one" ]
                 msg)
          in
          let shown () =
            "(" ^ String.concat " " (Array.to_list (Array.map (fun (l, _) -> if l = Ty.Nolabel then "_" else Ty.lbl_text l) ps)) ^ ")"
          in
          (* rule 2: each labelled argument fills the first unmatched parameter of its name *)
          Array.iteri
            (fun i (l, _, a) ->
              match l with
              | Ty.Nolabel -> ()
              | Ty.Labelled x | Ty.Optional x -> (
                  let rec find j =
                    if j >= np then None
                    else
                      match (slot.(j), fst ps.(j)) with
                      | `Free, (Ty.Labelled y | Ty.Optional y) when y = x -> Some j
                      | _ -> find (j + 1)
                  in
                  match (find 0, l) with
                  | None, _ -> unknown_label a (Printf.sprintf "%s has no parameter `%s`; it takes %s" who (Ty.lbl_text l) (shown ()))
                  | Some j, Ty.Optional _ when (match fst ps.(j) with Ty.Labelled _ -> true | _ -> false) ->
                      unknown_label a (Printf.sprintf "%s takes `~%s`, not `?%s`" who x x)
                  | Some j, _ -> slot.(j) <- `Arg i))
            written;
          let positional = List.filter (fun i -> let l, _, _ = written.(i) in l = Ty.Nolabel) (List.init n Fun.id) in
          let nonopt = Array.fold_left (fun k (l, _) -> match l with Ty.Optional _ -> k | _ -> k + 1) 0 ps in
          let res_var = match Ty.repr res with Ty.TVar _ -> true | _ -> false in
          let leftover =
            let q = ref positional in
            let take j = match !q with i :: r -> slot.(j) <- `Arg i; q := r | [] -> () in
            let labelled = Array.exists (fun (l, _) -> match l with Ty.Labelled _ -> true | _ -> false) ps in
            if List.length positional = n && n = nonopt && labelled && not res_var then
              (* rule 1, the omitted-labels total rule (OCaml's [ignore_labels]): the positional
                 arguments fill the non-optional parameters in order; an optional is erased while
                 a positional argument remains (so every optional before the last required one) *)
              Array.iteri (fun j (l, _) -> match l with Ty.Optional _ -> if !q <> [] then slot.(j) <- `Erased | _ -> take j) ps
            else
              (* rule 3: one scan; an unmatched optional is erased while positionals remain *)
              Array.iteri
                (fun j (l, _) ->
                  match (slot.(j), l) with
                  | `Free, Ty.Nolabel -> take j
                  | `Free, Ty.Optional _ -> if !q <> [] then slot.(j) <- `Erased
                  | _ -> ())
                ps;
            !q
          in
          (* each argument checked against its parameter, in written order *)
          let param_of = Array.make n (-1) in
          Array.iteri (fun j s -> match s with `Arg i -> param_of.(i) <- j | _ -> ()) slot;
          let targ = Array.make n None in
          Array.iteri
            (fun i (l, v, _) ->
              if param_of.(i) >= 0 then (
                let pl, pt = ps.(param_of.(i)) in
                targ.(i) <-
                  Some
                    (match (l, pl) with
                    | Ty.Labelled _, Ty.Optional _ ->
                        let ta = check_expr ctx v pt in
                        { ta with e = Ctor { ml = "Some"; path = []; args = [ ta ]; row_tag = false; fields = None }; ty = Ty.option_ pt }
                    | Ty.Optional _, _ -> check_expr ctx v (Ty.option_ pt)
                    | _ -> check_expr ctx v pt))
              else if not (List.mem i leftover) then targ.(i) <- Some (infer_expr ctx v))
            written;
          (* rule 5: the positional arguments left apply to the declared result *)
          let unfilled_label = Array.exists2 (fun s (l, _) -> s = `Free && (match l with Ty.Labelled _ -> true | _ -> false)) slot ps in
          let over =
            let rec go cur acc = function
              | [] -> Ok (List.rev acc, cur)
              | i :: rest as remaining -> (
                  let _, v, _ = written.(i) in
                  let fail () = List.iter (fun i -> let _, v, _ = written.(i) in targ.(i) <- Some (infer_expr ctx v)) remaining in
                  match Ty.repr cur with
                  | Ty.TArrow (Ty.Nolabel, p, r) -> targ.(i) <- Some (check_expr ctx v p); go r (i :: acc) rest
                  | TVar r when is_sentinel_cell ctx r -> fail (); Error ()
                  | TVar _ ->
                      let p = fresh ctx and r = fresh ctx in
                      ignore (unify_res ctx ~expected:(Ty.TArrow (Ty.Nolabel, p, r)) ~actual:cur);
                      targ.(i) <- Some (check_expr ctx v p);
                      go r (i :: acc) rest
                  | _ ->
                      (* the parameters a call can fill: an optional is erased, never filled positionally *)
                      let consumed = nonopt + List.length acc in
                      let fixes =
                        if List.length positional < n then []
                        else
                          match (node_text ctx f.loc, List.map (fun (x : Ast.expr) -> node_text ctx x.loc) (List.filteri (fun i _ -> i < consumed) args)) with
                          | Some ft, ts when List.for_all Option.is_some ts ->
                              [ replace_fix ctx ~applicability:Maybe ~path:e.path "drop the extra arguments"
                                  (Printf.sprintf "(%s %s)" ft (String.concat " " (List.map Option.get ts))) ]
                          | _ -> []
                      in
                      let label_it = unfilled_label in
                      arity_diag ~fixes
                        (Printf.sprintf "%s takes %d argument%s, %d given%s" fname consumed (if consumed = 1 then "" else "s") n
                           (if label_it then "; label it" else ""));
                      fail ();
                      Error ())
            in
            if leftover = [] then Ok ([], res)
            else if !label_err then (
              (* one error per root cause: the label error stands for the call *)
              List.iter (fun i -> let _, v, _ = written.(i) in targ.(i) <- Some (infer_expr ctx v)) leftover;
              Error ())
            else go res [] leftover
          in
          let all_targs () = List.filter_map Fun.id (Array.to_list targ) in
          match if !label_err then Error () else over with
          | Error () -> node (sentinel ctx) (App (tf, all_targs ()))
          | Ok (over_idx, final_res) -> (
              let arg i = Option.get targ.(i) in
              let k = let rec go j = if j < np && slot.(j) <> `Free then go (j + 1) else j in go 0 in
              (* over-application needs the whole spine filled: with a parameter left free the
                 leftover arguments apply past it, which only the eta form can say *)
              let prefix = Array.for_all Fun.id (Array.mapi (fun j s -> j < k || s = `Free) slot) && (over_idx = [] || k = np) in
              (* the written arguments in canonical order *)
              let canon_idx = List.filter_map (fun s -> match s with `Arg i -> Some i | _ -> None) (Array.to_list slot) @ over_idx in
              (* an atom: a variable, a literal, [Omit], [Some atom]; the arguments an eta body keeps
                 in place (the emitter's contraction needs atoms) *)
              let atom (x : Tast.expr) =
                match x.e with
                | Var _ | Lit _ | Omit -> true
                | Ctor { ml = "Some"; path = []; args = [ { e = Var _ | Lit _; _ } ]; _ } -> true
                | _ -> false
              in
              (* Trivial arguments (11 §2): evaluating them has no effect, so they stay in place when a
                 reordered call binds the others; a lambda literal is one *)
              let trivial (x : Tast.expr) = atom x || (match x.e with Lambda _ -> true | _ -> false) in
              let nontrivial =
                List.filter (fun i -> not ((if prefix then trivial else atom) (arg i))) canon_idx
              in
              let bind =
                (not prefix) || (canon_idx <> List.sort compare canon_idx && List.length nontrivial > 1)
              in
              (* fresh local names: none occurs in the callee or an argument, so none captures *)
              let used = Anf.names (mk e Ty.unit_ (Tuple (tf :: all_targs ()))) in
              let fresh_name base =
                let rec go k =
                  let c = if k = 0 then base else base ^ string_of_int k in
                  if Hashtbl.mem used c || Hashtbl.mem used (Tast.eta_param c) then go (k + 1) else c
                in
                let c = go (if base = "arg" then 1 else 0) in
                Hashtbl.replace used c ();
                c
              in
              let var_of (x : Tast.expr) name ty = { x with e = Var { ml = name; path = []; pure = false; def = None; nli = None; lemma = false }; ty } in
              let binds = ref [] in
              let bound x = let nm = fresh_name "arg" in binds := (Tast.PVar nm, x) :: !binds; var_of x nm x.ty in
              let tf' = if bind && (match tf.e with Var _ | Lambda _ -> false | _ -> true) then bound tf else tf in
              let final = Array.make n None in
              List.iter (fun i -> final.(i) <- Some (if bind && List.mem i nontrivial then bound (arg i) else arg i)) (List.sort compare canon_idx);
              let fin i = Option.get final.(i) in
              let over_args = List.map fin over_idx in
              let omit pt = mk e (Ty.option_ pt) Omit in
              let canon j = match slot.(j) with `Arg i -> fin i | `Erased -> omit (snd ps.(j)) | `Free -> assert false in
              let body =
                if prefix then
                  let rest = List.filteri (fun j _ -> j >= k) (Array.to_list ps) in
                  let ty = if over_idx = [] then Ty.larrows rest res else final_res in
                  mk e ty (App (tf', List.init k canon @ over_args))
                else
                  (* eta-expansion, as OCaml's [type_application] does: a lambda over the unmatched
                     parameters before the last consumed one, in order, around the call that
                     consumes the spine up to it; the parameters after it stay in the result
                     (a staged callee runs when the last supplied argument arrives,
                     as in the emitted OCaml). An over-application consumes the whole spine. The
                     parameters are compiler eta parameters ([Tast.eta_param]): the emitter
                     contracts only such a lambda. *)
                  let last =
                    if over_idx <> [] then np - 1
                    else
                      let rec go j = if j < 0 then -1 else if slot.(j) <> `Free then j else go (j - 1) in
                      go (np - 1)
                  in
                  let params = ref [] in
                  let inner =
                    List.init (last + 1) (fun j ->
                        match slot.(j) with
                        | `Free ->
                            let l, pt = ps.(j) in
                            let nm = Tast.eta_param (fresh_name (match l with Ty.Labelled x | Ty.Optional x -> x | Ty.Nolabel -> "arg")) in
                            let bt = match l with Ty.Optional _ -> Ty.option_ pt | _ -> pt in
                            params := (nm, bt, (l, pt)) :: !params;
                            var_of (mk e bt Omit) nm bt
                        | _ -> canon j)
                  in
                  let params = List.rev !params in
                  let rest = List.filteri (fun j _ -> j > last) (Array.to_list ps) in
                  let call_ty = if over_idx = [] then Ty.larrows rest res else final_res in
                  let call = mk e call_ty (App (tf', inner @ over_args)) in
                  mk e (Ty.larrows (List.map (fun (_, _, c) -> c) params) call_ty) (Lambda (List.map (fun (nm, bt, _) -> (nm, bt)) params, call))
              in
              let whole = match !binds with [] -> body | bs -> mk e body.ty (Let (List.rev bs, body)) in
              (match (prelude_op, List.init k canon) with
              | Some op, (a0 : Tast.expr) :: _ when List.mem op comparisons -> comparison ctx ~loc:e.loc ~path:e.path op a0.ty
              | _ -> ());
              (* a slot key is compared to drop stale responses *)
              (match tf.e with
               | Var { nli = Some { origin = `Prelude; ml_name = ("Nl_rt.Ui.load" | "Nl_rt.Ui.settle") as ml; _ }; _ } -> (
                   match List.init k canon with
                   | _ :: (key : Tast.expr) :: _ ->
                       let op = if ml = "Nl_rt.Ui.load" then "Ui.load" else "Ui.settle" in
                       let rec once_in t =
                         if ty_once ctx (ref []) t then Some t
                         else match Ty.repr t with Ty.TTuple ts -> List.find_map once_in ts | TCon (_, ts) -> List.find_map once_in ts | _ -> None
                       in
                       (match once_in key.ty with
                        | Some o ->
                            report ctx
                              (not_comparable_diag ~loc:key.loc ~path:key.path ~env:(env_excerpt ctx) op key.ty
                                 ( "the once type " ^ Ty.to_string o,
                                   Some "a slot key is compared to drop stale responses: key by data (an id, a range, the query)" ))
                        | None -> comparison ctx ~loc:key.loc ~path:key.path op key.ty)
                   | _ ->
                       (* a partial application hides the key from this hook *)
                       let op = if ml = "Nl_rt.Ui.load" then "Ui.load" else "Ui.settle" in
                       let key_ty =
                         match Ty.repr tf.ty with
                         | Ty.TArrow (_, _, b) -> ( match Ty.repr b with Ty.TArrow (_, kt, _) -> kt | _ -> b)
                         | t -> t
                       in
                       report ctx
                         (not_comparable_diag ~loc:e.loc ~path:e.path ~env:(env_excerpt ctx) op key_ty
                            ("a key the call does not supply (a partial application)", Some ("apply `" ^ op ^ "` to the slot and the key in one call"))))
               | _ -> ());
              match (prelude_op, whole.e, Ty.repr whole.ty) with
              | Some (("/" | "mod") as op), App (_, [ a; b ]), Ty.TCon ({ name = "int"; _ }, []) ->
                  (* a checked node (06 §6: the refinement checker proves the divisor nonzero) *)
                  finish ctx e (mk e a.ty (if op = "mod" then Rem (a, b) else Div (a, b))) want
              | _ -> finish ctx e whole want))

and record ctx (e : Ast.expr) fs want =
  let node ty d = finish ctx e (mk e ty d) want in
  match fs with
  | [] -> node (sentinel ctx) (Record ([], []))
  | ((f0 : ident), _) :: _ -> (
      let qual = label_path_s ctx ~loc:e.loc ~path:e.path (List.map (fun ((f : ident), _) -> f.name) fs) in
      let fs = List.map (fun (f, x) -> (unqualify f, x)) fs in
      match first_field ~qual ctx (List.map fst fs) with
      | None ->
          no_field ctx ~loc:e.loc ~path:e.path f0.name;
          let tfs = List.map (fun ((f : ident), x) -> (f.name, infer_expr ctx x)) fs in
          node (sentinel ctx) (Record (tfs, qual))
      | Some fi ->
          private_ctor ctx ~loc:e.loc ~path:e.path fi.ftype_name fi.fprivate;
          let rty, _, ftys = inst_fields ~qual ctx fi fi.all_fields in
          node rty (Record (record_fields ctx e fs ~fi ~ftys ~what:("record " ^ fi.ftype_name), qual)))

(* The fields [fs] of the record expression [e] checked against [ftys] (every one of [fi]'s fields
   listed once, no other): the typed fields in the order written. [what] names the record in the
   missing-field message, and an owner other than the type in the unknown-field one. *)
and record_fields ?owner ctx (e : Ast.expr) fs ~(fi : Env.field_info) ~ftys ~what =
  let seen = ref [] and unknown = ref [] in
  let tfs =
    List.mapi
      (fun i ((f : ident), x) ->
        let dup = List.mem f.name !seen in
        match List.assoc_opt f.name ftys with
        | Some t when not dup ->
            seen := f.name :: !seen;
            (f.name, check_expr ctx x t)
        | Some _ ->
            missing_field ctx ~loc:e.loc ~path:e.path (Printf.sprintf "field %s is listed twice" f.name);
            (f.name, infer_expr ctx x)
        | None ->
            unknown := (f.name, i) :: !unknown;
            (f.name, infer_expr ctx x))
      fs
  in
  let missing = List.filter (fun n -> not (List.mem n !seen)) fi.all_fields in
  if !unknown <> [] then
    unknown_fields ctx ~loc:e.loc ~path:e.path ~fi ?owner ~key_path:(fun i -> e.path @ [ 2 * i ]) ~missing
      (List.rev !unknown)
  else if missing <> [] then (
     let last = snd (List.nth fs (List.length fs - 1)) in
     let fixes =
       [ { Diag.title = "add fields " ^ String.concat ", " missing; applicability = Hint; kind = None; cls = Local;
           edits =
             [ Insert_after
                 { file = ctx.st.file; path = last.path;
                   insert_after = String.concat " " (List.map (fun n -> n ^ " <hole>") missing) } ] } ]
     in
     missing_field ctx ~loc:e.loc ~path:e.path ~missing ~fixes
       (Printf.sprintf "%s is missing field%s %s" what
          (if List.length missing = 1 then "" else "s")
          (String.concat ", " missing)));
  tfs

(* ---------- patterns ---------- *)

(* Check [p] against [ty]; returns the typed pattern and its bindings. Errors are reported at
   [loc]/[path] (patterns carry no spans). *)
and check_pat ctx ?gadt ~loc ~path (p : Ast.pat) (ty : Ty.t) : Tast.pat * (ident * Ty.t) list =
  let go = check_pat ctx ?gadt ~loc ~path in
  let unify_p actual = ignore (unify_at ctx ~loc ~path ~expected:ty ~actual) in
  match p with
  | PWild -> (Tast.PWild, [])
  | PVar id ->
      record_pat_ty ctx id ty;
      (Tast.PVar (local_ml id), [ (id, ty) ])
  | PLit l ->
      unify_p (lit_ty l);
      (Tast.PLit l, [])
  | PCtor ([], "Error", [ PCtor ([], c, ps) ]) when not (is_declared_ctor ctx c) ->
      (* a row-tag pattern: C must be in a closed scrutinee row, is added to an open one *)
      let tys = List.map (fun _ -> fresh ctx) ps in
      let p = payload_of tys in
      tag_use ctx ~loc ~path c p;
      let err = fresh ctx in
      unify_p (Ty.result_ (fresh ctx) err);
      (match err_row err with
      | Some r when row_closed r && (not (List.mem_assoc c (Ty.view_row r).tags)) && not (has_sentinel ctx err) ->
          report ctx
            (Diag.make ~code:"type/mismatch" ~span:loc ~path ~env:(env_excerpt ctx) ~expected:(Ty.to_string err)
               ~actual:(Ty.to_string (closed_row [ (c, p) ]))
               ~fixes:[ hint (Printf.sprintf "match only tags of %s, or drop the (Error %s) arm" (Ty.to_string err) c) ]
               (Printf.sprintf "tag %s is not in %s" c (Ty.to_string err)))
      | _ -> ignore (unify_at ctx ~loc ~path ~expected:err ~actual:(Ty.TRow { tags = [ (c, p) ]; rest = Ty.fresh_rest ctx.level })));
      let tps, bs = List.split (List.map2 go ps tys) in
      (Tast.PCtor ("Error", [ Tast.PCtor (c, tps, true, [], None) ], false, [], None), List.concat bs)
  | PCtor (qp, name, ps) -> (
      match Env.lookup_ctor ctx.env qp name with
      | _ when self_qualified ctx ~loc ~path qp name ->
          let tps, bs = List.split (List.map (fun p -> go p (sentinel ctx)) ps) in
          (Tast.PCtor (name, tps, false, qp, None), List.concat bs)
      | None ->
          unbound_ctor ctx ~loc ~path qp name;
          let tps, bs = List.split (List.map (fun p -> go p (sentinel ctx)) ps) in
          (Tast.PCtor (name, tps, false, qp, None), List.concat bs)
      | Some ({ cfields = Some names; _ } as ci) -> (
          (* an inline record constructor: [(C {f ..})] binds the listed fields, [(C _)] none; the
             sub-patterns are one per field, positionally *)
          let res, cargs = inst_ctor ctx ci in
          unify_p res;
          let emit_path = ctor_emit_path qp name ci in
          let wild = List.map (fun _ -> Tast.PWild) names in
          match ps with
          | [ PWild ] -> (Tast.PCtor (name, wild, false, emit_path, Some names), [])
          | [ PRecord lids ] ->
              (* an inline record's labels belong to the constructor's module; a
                 qualifier naming another module is type/mixed-qualifier, as two qualifiers in one listing are.
                 The qualifier is compared by what it resolves to, not as written, so
                 (Out {M.n}) under (open M) or inside M is clean; one report when both faults hold *)
              let quals =
                List.filter_map (fun (l, _) -> match Env.split_label l with [], _ -> None | q, _ -> Some q) lids
              in
              let mixed = List.length (List.sort_uniq compare quals) > 1 in
              let lq = match quals with q :: _ -> q | [] -> [] in
              let same_ctor () =
                match Env.lookup_ctor ctx.env lq name with
                | Some c -> c == ci
                | None ->
                    (* inside the constructor's own module, whose path is not yet a module to look up *)
                    let mp = Env.module_path ctx.env in
                    let n = List.length mp and k = List.length lq in
                    k <= n
                    && List.filteri (fun i _ -> i >= n - k) mp = lq
                    && (match Env.lookup_ctor ctx.env [] name with Some c -> c == ci | None -> false)
              in
              if mixed || (lq <> [] && not (same_ctor ())) then
                report ctx
                  (Diag.make ~code:"type/mixed-qualifier" ~span:loc ~path
                     ~fixes:[ hint (Printf.sprintf "write the labels with %s's module, or unqualified" name) ]
                     "labels of one record use one qualifier");
              let ids = List.map snd lids in
              let ftys = List.combine names cargs in
              let unknown = ref [] in
              let bs =
                List.mapi
                  (fun k (i : ident) ->
                    match List.assoc_opt i.name ftys with
                    | Some t -> record_pat_ty ctx i t; (i, t)
                    | None ->
                        unknown := (i.name, k) :: !unknown;
                        (i, sentinel ctx))
                  ids
              in
              if !unknown <> [] then
                unknown_fields ctx ~loc ~path ~fi:(inline_fi ci names) ~owner:(inline_owner name) (List.rev !unknown);
              let sub n =
                match List.find_opt (fun (i : ident) -> i.name = n) ids with Some i -> Tast.PVar (local_ml i) | None -> Tast.PWild
              in
              (Tast.PCtor (name, List.map sub names, false, emit_path, Some names), bs)
          | _ ->
              inline_refused ctx ~loc ~path name names;
              (* the written binders are bound, unchecked, so the arm reports nothing more *)
              let bs = List.map (fun i -> (i, sentinel ctx)) (List.concat_map Ast.pat_idents ps) in
              (Tast.PCtor (name, wild, false, emit_path, Some names), bs))
      | Some ci ->
          let cargs =
            match (gadt, ci.cgadt) with
            | Some g, Some names -> gadt_ctor_pat ctx g ~unify_p ~name ci names ty
            | None, Some _ -> gadt_let_pat ctx ~unify_p ci ty
            | _, None ->
                let res, cargs = inst_ctor ctx ci in
                unify_p res;
                cargs
          in
          let n = List.length ps and k = List.length cargs in
          if n <> k then
            report ctx
              (Diag.make ~code:"type/arity" ~span:loc ~path
                 ~fixes:[ hint (Printf.sprintf "match %s with exactly %d argument pattern%s" name k (if k = 1 then "" else "s")) ]
                 (Printf.sprintf "constructor %s takes %d argument%s, %d given in a pattern" name k
                    (if k = 1 then "" else "s") n));
          let tys = List.mapi (fun i _ -> match List.nth_opt cargs i with Some t -> t | None -> sentinel ctx) ps in
          let tps, bs = List.split (List.map2 go ps tys) in
          (Tast.PCtor (name, tps, false, ctor_emit_path qp name ci, None), List.concat bs))
  | PList ps ->
      let el = fresh ctx in
      unify_p (Ty.list_ el);
      let tps, bs = List.split (List.map (fun p -> go p el) ps) in
      (Tast.PList tps, List.concat bs)
  | PCons (a, b) ->
      let el = fresh ctx in
      unify_p (Ty.list_ el);
      let ta, ba = go a el in
      let tb, bb = go b ty in
      (Tast.PCons (ta, tb), ba @ bb)
  | PTuple ps ->
      let tys = List.map (fun _ -> fresh ctx) ps in
      unify_p (Ty.TTuple tys);
      let tps, bs = List.split (List.map2 go ps tys) in
      (Tast.PTuple tps, List.concat bs)
  | PRecord lids -> (
      let qual = label_path_s ctx ~loc ~path (List.map fst lids) in
      let ids = List.map snd lids in
      (* a label listed twice, compared unqualified (the parser's binder check sees the same names) *)
      (match List.find_opt (fun (i : ident) -> List.length (List.filter (fun (j : ident) -> j.name = i.name) ids) > 1) ids with
       | Some i -> missing_field ctx ~loc ~path (Printf.sprintf "field %s is listed twice" i.name)
       | None -> ());
      match ids with
      | [] -> (Tast.PRecord ([], { rqual = []; rty = None }), [])
      | i0 :: _ -> (
          match first_field ~qual ctx ids with
          | None ->
              no_field ctx ~loc ~path i0.name;
              (Tast.PRecord ([], { rqual = qual; rty = None }), List.map (fun i -> (i, sentinel ctx)) ids)
          | Some fi ->
              let rty, _, ftys = inst_fields ~qual ctx fi fi.all_fields in
              unify_p rty;
              let unknown = ref [] in
              let bs =
                List.mapi
                  (fun k (i : ident) ->
                    match List.assoc_opt i.name ftys with
                    | Some t -> (i, t)
                    | None ->
                        unknown := (i.name, k) :: !unknown;
                        (i, sentinel ctx))
                  ids
              in
              if !unknown <> [] then unknown_fields ctx ~loc ~path ~fi (List.rev !unknown);
              let mutable_ (i : ident) =
                match Env.lookup_field_in ctx.env qual i.name with
                | Some g when g.ftype_name = fi.ftype_name -> g.fmutable
                | _ -> true (* unknown field: already reported; claim nothing *)
              in
              (Tast.PRecord (List.map (fun (i : ident) -> (i.name, local_ml i, mutable_ i)) ids, { rqual = qual; rty = Some rty }), bs)))
  | PAs (q, id) ->
      let tq, bs = go q ty in
      record_pat_ty ctx id ty;
      (Tast.PAs (tq, local_ml id), bs @ [ (id, ty) ])
  | POr alts -> (
      (* each alternative's GADT outcome on its own: the arm is impossible only when all are. Each
         alternative is refined from the same starting equations; the arm gets the intersection
         (syntactic equality of pairs) of the new equations of its possible alternatives, which
         holds whichever alternative matched *)
      let outs = ref [] in
      let eqs0 = !Ty.equations in
      let n0 = List.length eqs0 in
      let res =
        List.map
          (fun a ->
            match gadt with
            | None -> go a ty
            | Some g ->
                let saved = g.outcome in
                g.outcome <- `Ok;
                Ty.equations := eqs0;
                let r = go a ty in
                outs := (g.outcome, List.filteri (fun i _ -> i >= n0) !Ty.equations) :: !outs;
                g.outcome <- saved;
                r)
          alts
      in
      (match gadt with
      | Some g when !outs <> [] ->
          let outs = List.rev !outs in
          let is_imp = function `Impossible _ -> true | _ -> false in
          let possible = List.filter (fun (o, _) -> not (is_imp o)) outs in
          (* a guarded or-pattern keeps no equations (03 §4.4): it is never split at emission, and
             OCaml's or-pattern keeps none *)
          let inter =
            match List.map snd possible with
            | _ when g.guarded -> []
            | [] -> []
            | first :: rest ->
                List.filter (fun (p, t) -> List.for_all (List.exists (fun (q, u) -> p = q && syn_eq t u)) rest) first
          in
          Ty.equations := eqs0 @ inter;
          if inter <> [] then g.split_or <- true;
          if g.outcome = `Ok then
            if possible = [] then g.outcome <- fst (List.hd outs)
            else (
              Option.iter (fun (o, _) -> g.outcome <- o) (List.find_opt (function `Not_abstract _, _ -> true | _ -> false) outs);
              List.iteri
                (fun k (o, _) ->
                  match o with
                  | `Impossible (name, st, rt) -> g.alt_imps <- g.alt_imps @ [ (k + 1, name, st, rt) ]
                  | _ -> ())
                outs)
      | _ -> ());
      match res with
      | [] -> (Tast.POr [], [])
      | (_, b0) :: rest ->
          let key (i : ident) = (i.name, i.mark) in
          let names bs = List.sort compare (List.map (fun (i, _) -> key i) bs) in
          List.iter
            (fun (_, bi) ->
              if names bi <> names b0 then
                report ctx
                  (Diag.make ~code:"type/mismatch" ~span:loc ~path ~env:(env_excerpt ctx)
                     ~expected:(String.concat " " (List.map fst (names b0)))
                     ~actual:(String.concat " " (List.map fst (names bi)))
                     ~fixes:[ hint "bind the same variables in every alternative" ]
                     "alternatives of an or-pattern must bind the same names")
              else
                List.iter
                  (fun (i, t) ->
                    let t0 = snd (List.find (fun (j, _) -> key j = key i) b0) in
                    ignore (unify_at ctx ~loc ~path ~expected:t0 ~actual:t))
                  bi)
            rest;
          (Tast.POr (List.map fst res), b0))
  | PAnnot (q, t) ->
      let rt = resolve_in ctx (ref []) ~mode:`Local ~loc ~path t in
      unify_p rt;
      go q rt

(* A GADT constructor pattern: instantiate on fresh cells (recorded in [g] with their
   written names), then refine the scrutinee-side type [ty] against the instantiated result instead
   of unifying. An unbound [ty] is first given the GADT's head on fresh variables. New equations
   join [Ty.equations] (in force for later siblings and the arm); another outcome is recorded. *)
and gadt_ctor_pat ctx g ~unify_p ~name (ci : Env.ctor_info) names ty =
  let cells = List.map (fun _ -> ref (Ty.Unbound (Ty.fresh_id (), ctx.level))) ci.cparams in
  let m = List.map2 (fun id r -> (id, Ty.TVar r)) ci.cparams cells in
  let res = Ty.subst m ci.cresult and cargs = List.map (Ty.subst m) ci.cargs in
  let names = if List.length names = List.length cells then names else List.map (fun _ -> "t") cells in
  g.cells <- g.cells @ List.combine cells names;
  g.owners <- g.owners @ List.map (fun c -> (c, name)) cells;
  g.refined <- true;
  let unknown =
    match (Ty.repr ty, res) with
    | Ty.TVar { contents = Unbound _ }, TCon (p, args) ->
        unify_p (Ty.TCon (p, List.map (fun _ -> fresh ctx) args));
        true
    | _ -> false
  in
  (match
     Gadt.refine ~unknown ~known:(Gadt.known ctx.env) ~eqs:!Ty.equations ~fresh:(List.map fst g.cells) ~scrut:ty ~result:res
   with
  | Refined eqs -> Ty.equations := !Ty.equations @ eqs
  | Impossible _ -> if g.outcome = `Ok then g.outcome <- `Impossible (name, ty, res)
  | Not_abstract w -> if g.outcome = `Ok then g.outcome <- `Not_abstract (name, ty, w));
  cargs

(* A GADT constructor pattern where no refinement is allowed (let, let?):
   instantiate, link the result's cells into [ty] by [Gadt.refine] with the equations thrown away,
   report nothing (the refutable pattern is the let's own diagnostic). *)
and gadt_let_pat ctx ~unify_p (ci : Env.ctor_info) ty =
  let cells = List.map (fun _ -> ref (Ty.Unbound (Ty.fresh_id (), ctx.level))) ci.cparams in
  let m = List.map2 (fun id r -> (id, Ty.TVar r)) ci.cparams cells in
  let res = Ty.subst m ci.cresult and cargs = List.map (Ty.subst m) ci.cargs in
  let unknown =
    match (Ty.repr ty, res) with
    | Ty.TVar { contents = Unbound _ }, TCon (p, args) ->
        unify_p (Ty.TCon (p, List.map (fun _ -> fresh ctx) args));
        true
    | _ -> false
  in
  ignore (Gadt.refine ~unknown ~known:(Gadt.known ctx.env) ~eqs:!Ty.equations ~fresh:cells ~scrut:ty ~result:res);
  cargs

(* ---------- typed AST walk ---------- *)

(* [f] on every expression of [e], parents before children. *)
let rec iter_expr f (e : Tast.expr) =
  f e;
  let go = iter_expr f in
  match e.e with
  | Lit _ | Var _ | Todo _ | Unreachable | Omit -> ()
  | Ctor { args; _ } | List args | Tuple args | Do args -> List.iter go args
  | App (x, xs) -> go x; List.iter go xs
  | Record (fs, _) -> List.iter (fun (_, x) -> go x) fs
  | Update (x, fs, _) -> go x; List.iter (fun (_, y) -> go y) fs
  | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) -> go x
  | RuntimeCheck (_, p, k) -> go p; go k
  | Assert (x, _) | Assume x -> go x
  | Lambda (_, b) -> go b
  | Let (bs, b) -> List.iter (fun (_, x) -> go x) bs; go b
  | LetQ { binds; body; _ } -> List.iter (fun (_, x, _) -> go x) binds; go body
  | Letrec (fs, b) -> List.iter (fun (_, _, _, x) -> go x) fs; go b
  | If (a, b, c) -> go a; go b; go c
  | Match (s, cls) -> go s; List.iter (fun (c : Tast.clause) -> Option.iter go c.guard; go c.body) cls
  | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> go a; go b
  | Parallel { pool; binds; body } -> go pool; List.iter (fun (_, x) -> go x) binds; go body
  | Unsafe (x, _) -> go x

