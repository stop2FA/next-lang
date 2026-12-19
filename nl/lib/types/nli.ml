(* .nli signature files (11 §6 and Addenda). Syntax only; [Env.load_nli] turns items into environments.

   Attribute order is fixed: shim? catch? paid? partial? effect-ambient? pure? countable? affine? borrow? sendable? audit? target?
   ([pure] is this compiler's addition, placed after the spec'd ones and before [sendable]; [(countable)],
   on a val only, marks a query whose text is a bare insert/update/delete/merge; [(target ocaml|melange)],
   on a val or type item, names the one emit target it exists under; it is stored, Target_check
   enforces it).
   A prelude .nli may also hold [(example EXPR)] forms: they are not items; they are returned beside
   the items by {!parse_with_examples}; a user .nli example is refused.
   [sendable] MUST be accompanied by a non-empty [(audit "...")] (send/missing-audit). Names may be
   dotted ([Stdenv.stdout]) and then live in a nested module; [(shim "Path")] on a [type] gives the
   OCaml spelling of the type. A [val] type is any 02 type, refinements [{x : T | p}] and named arrow
   arguments [(x : T)] included (02 §3.2 [argty]); the type checker erases them, the refinement checker
   reads them ({!refined}). Its outermost arrow may label arguments, [(~x : T)] (02 §3.1): calls emit
   [~x:arg] (Labels). *)

(* one spec of a typed catch row as written: the tag, the OCaml exception path of a [(Tag "M.Exn")]
   spec (None: a known tag, {!Catch_table}), the spec's span. A spec of another shape is stored with
   the tag [""]; [catch_check] refuses it. *)
type catch_spec = string * string option * Loc.span

type catch_kind = [ `Opt | `Str | `Row of catch_spec list ]

type attr = Shim of string | Partial | Effect_ambient | Sendable | Audit of string | Pure
  | Catch of catch_kind
      (* the OCaml value raises; [(catch)] declares its result [(option T)], [(catch string)]
         [(result T string)], and the emitter wraps every call of it. [(catch Tag…)] declares
         [(result T (| Tag…))], the named exceptions the row's constructors, nothing else caught *)
  | Paid of int
      (* [(paid n)], n > 0 ([(paid)] is [(paid 1)]): the value takes [~quota : Quota.t]
         first, and the emitter charges n units of it before every call (the shim never sees it) *)
  | Private  (* a type item's bare [private], directly after its variant or record definition (11 §6) *)
  | Lemma  (* never written: a value that is a lemma (06 §5), a user (lemma ..), a sig's or a .nli's bodiless one *)
  | Provenance  (* never written: a user .nli val whose shape needs (audit "reason") (11 §6); trust.provenance counts it *)
  | Once  (* a type item's bare [once], after [opaque] or the definition: an affine type *)
  | Phantom of string list  (* a type item's (phantom tv ..): parameters the shim's OCaml type lacks *)
  | Affine of string list  (* a val's (affine a ..): the type variables a once type may instantiate *)
  | Borrow of string list  (* a val's (borrow x ..): the named parameters a call does not consume *)
  | Target of string  (* a val's or type's (target ocaml) or (target melange): the only emit target it exists under *)
  | Countable  (* a val's (countable): a query whose tag carries a row count; lint/sql-blind-write reads it *)

type item =
  | NType of { name : string; params : string list; def : Ast.tydef option; attrs : attr list; span : Loc.span; path : int list }
  | NVal of { name : string; ty : Ast.ty; attrs : attr list; span : Loc.span; path : int list }
      (* span, path: the item's form in the .nli file (the send pass reports audit and import sites there) *)

(* a prelude (example EXPR): [etext] the whole form as written; [eanchor] the nearest preceding val or
   type item's name (None: the module's own, before any item); [emelange] the example names an item of
   its module that exists under melange only, so it is type-checked there and never run *)
type example = { etext : string; eanchor : string option; emelange : bool; espan : Loc.span }

let prelude_files : (string * string) list = Prelude_files.files

(* Whether a written type carries a refinement anywhere ({x : T | p}, 02 §3.2): such a [val] item is
   a refined interop signature, trusted and counted in the trust report.
   [aliases]: the alias items of the same .nli file, (dotted name as written, body); a type naming one
   whose body is refined, directly or through another of them, is refined too. An unqualified name is
   a [TVar] as written (Core_parse.ty), a dotted one a [TName]. *)
let refined ?(aliases : (string * Ast.ty) list = []) (t : Ast.ty) =
  let rec go seen (t : Ast.ty) =
    let named n = (not (List.mem n seen)) && match List.assoc_opt n aliases with Some b -> go (n :: seen) b | None -> false in
    match t with
    | TRefine _ -> true
    | TVar n -> named n
    | TName (p, n, ts) -> named (String.concat "." (p @ [ n ])) || List.exists (go seen) ts
    | TTuple ts -> List.exists (go seen) ts
    | TArrow (ps, r) -> List.exists (fun (_, t) -> go seen t) ps || go seen r
    | TResult (t, RowType e) -> go seen t || go seen e
    | TResult (t, Row tags) -> go seen t || List.exists (fun (_, ts) -> List.exists (go seen) ts) tags
    | TSendable t -> go seen t
  in
  go [] t

(* The alias items of a .nli file, (dotted name as written, body): the [aliases] of {!refined}. *)
let alias_defs (items : item list) =
  List.filter_map (function NType { name; def = Some (Ast.Alias t); _ } -> Some (name, t) | _ -> None) items

(* in a written arrow (a sig or .nli val, a .nli lemma's folded contract), an optional parameter
   [(?x : T)] may be absent, so no later component and no result may name [x] in a refinement. The
   first such [x], outermost arrow first. *)
let rec optional_named (t : Ast.ty) : string option =
  let rec names x (s : Sexp.t) =
    match s.node with
    | Atom (Ident, a) -> a = x || String.starts_with ~prefix:(x ^ ".") a
    | Atom _ -> false
    | List (_, xs) -> List.exists (names x) xs
  in
  (* a refinement inside [t] whose predicate names [x] (a binder [x] of its own shadows it) *)
  let rec mentions x (t : Ast.ty) =
    match t with
    | TRefine (v, b, p) -> (v <> x && names x p) || mentions x b
    | TVar _ -> false
    | TName (_, _, ts) | TTuple ts -> List.exists (mentions x) ts
    | TArrow (ps, r) -> List.exists (fun (_, t) -> mentions x t) ps || mentions x r
    | TResult (t, RowType e) -> mentions x t || mentions x e
    | TResult (t, Row tags) -> mentions x t || List.exists (fun (_, ts) -> List.exists (mentions x) ts) tags
    | TSendable t -> mentions x t
  in
  match t with
  | TArrow (ps, r) -> (
      let rec go = function
        | [] -> None
        | (n, pt) :: rest -> (
            match optional_named pt with
            | Some x -> Some x
            | None -> (
                match Ast.lbl_of_name n with
                | Optional x when List.exists (fun (_, t) -> mentions x t) rest || mentions x r -> Some x
                | _ -> go rest))
      in
      match go ps with Some x -> Some x | None -> optional_named r)
  | TVar _ -> None
  | TName (_, _, ts) | TTuple ts -> List.find_map optional_named ts
  | TRefine (_, b, _) | TSendable b -> optional_named b
  | TResult (t, RowType e) -> ( match optional_named t with Some x -> Some x | None -> optional_named e)
  | TResult (t, Row tags) -> ( match optional_named t with Some x -> Some x | None -> List.find_map (fun (_, ts) -> List.find_map optional_named ts) tags)

let optional_named_diag ~span ~path x =
  Diag.make ~code:"refine/bad-pred" ~span ~path
    ~fixes:[ { Diag.title = Printf.sprintf "make `?%s` a labelled `~%s` parameter, or drop the reference" x x; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "an optional parameter `?%s` may be absent and cannot be named by a later component" x)

(* over a parsed .nli's vals and lemmas, at their items; the items stay usable *)
let optionals_named items =
  List.filter_map
    (function NVal { ty; span; path; _ } -> Option.map (optional_named_diag ~span ~path) (optional_named ty) | NType _ -> None)
    items

(* a type definition (alias, record, variant, gadt) whose body names a type variable outside its head is
   refused, as the .nl checker refuses it: [Env.convert_ty] reads every lowercase name the file does not declare as a
   variable, so such a body would be any type at each use. Every .nli, with or without a policy; the prelude too *)
let head_free_vars items =
  let declared = List.filter_map (function NType { name; _ } when not (String.contains name '.') -> Some name | _ -> None) items in
  let rec free params (t : Ast.ty) =
    match t with
    | TVar n -> if List.mem n params || List.mem n declared then [] else [ n ]
    | TArrow (ps, r) -> List.concat_map (fun (_, p) -> free params p) ps @ free params r
    | TName (_, _, ts) | TTuple ts -> List.concat_map (free params) ts
    | TRefine (_, b, _) | TSendable b -> free params b
    | TResult (a, RowType e) -> free params a @ free params e
    | TResult (a, Row r) -> free params a @ List.concat_map (fun (_, ts) -> List.concat_map (free params) ts) r
  in
  let body : Ast.tydef -> Ast.ty list = function
    | Alias t -> [ t ]
    | Record fs -> List.map (fun (f : Ast.field) -> f.fty) fs
    | Variant (cs, rs) -> List.concat_map snd cs @ List.concat_map (fun (_, fs) -> List.map (fun (f : Ast.field) -> f.fty) fs) rs
    | Gadt gs -> List.concat_map (fun (g : Ast.gctor) -> g.gresult :: List.map snd g.gargs) gs
  in
  List.filter_map
    (function
      | NType { params; def = Some d; span; path; _ } -> (
          match List.concat_map (free params) (body d) with
          | v :: _ ->
              Some
                (Diag.make ~code:"type/unknown" ~span ~path
                   ~fixes:[ { Diag.title = Printf.sprintf "add %s to the parameters in the type's head" v; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                   (Printf.sprintf "type variable %s is not declared in the type's head" v))
          | [] -> None)
      | _ -> None)
    items

let bad (s : Sexp.t) expected msg =
  Diag.make ~code:"parse/bad-form" ~span:s.span ~path:s.path ~expected msg

(* ---------- once types in written types ----------

   [is_once mods n]: the written name [mods.n] (a [TVar n] when [mods = []]) denotes a once type or
   an affine type variable. The pass-through heads carry a component's once-ness: option,
   result, tuples and [Outcome.t]. *)
let pass_through mods n = (mods = [] && (n = "option" || n = "result")) || (mods = [ "Outcome" ] && n = "t")

let rec written_once ~is_once (t : Ast.ty) =
  let go = written_once ~is_once in
  match t with
  | TVar n -> is_once [] n
  | TName (mods, n, args) -> is_once mods n || (pass_through mods n && List.exists go args)
  | TTuple ts -> List.exists go ts
  | TResult (a, RowType e) -> go a || go e
  | TResult (a, Row tags) -> go a || List.exists (fun (_, ts) -> List.exists go ts) tags  (* a row passes once-ness through *)
  | TRefine (_, b, _) | TSendable b -> go b
  | TArrow _ -> false

(* The node [t] itself (not its subterms) holds a once type where no once value may be: a type
   argument of a head that is neither pass-through nor once. The holder as written and the once
   component. *)
let container_at ~is_once (t : Ast.ty) : (string * string) option =
  match t with
  | TName (mods, n, args) when not (pass_through mods n || is_once mods n) ->
      Option.map (fun a -> (String.concat "." (mods @ [ n ]), Ast.ty_text a)) (List.find_opt (written_once ~is_once) args)
  | _ -> None

(* the first node of [t], outermost first, that {!container_at} refuses *)
let rec in_container ~is_once (t : Ast.ty) : (string * string) option =
  match container_at ~is_once t with Some x -> Some x | None -> List.find_map (in_container ~is_once) (match t with
    | TVar _ -> []
    | TArrow (ps, r) -> List.map snd ps @ [ r ]
    | TName (_, _, args) -> args
    | TTuple ts -> ts
    | TRefine (_, b, _) | TSendable b -> [ b ]
    | TResult (a, RowType e) -> [ a; e ]
    | TResult (a, Row r) -> a :: List.concat_map snd r)

let clip n s = if String.length s <= n then s else String.sub s 0 (n - 3) ^ "..."

(* once/in-container at a written type: [holder] holds the once [comp] *)
let in_container_diag ~span ~path (holder, comp) =
  Diag.make ~code:"once/in-container" ~span ~path
    ~fixes:[ { Diag.title = "pass the once value on its own; only option, result, tuples, Outcome.t and once types may hold one"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "`%s` cannot hold the once type `%s`: a container is many uses" (clip 40 holder) (clip 60 comp))

(* once/in-container at a declaration: the non-once type [name] holds the once [comp] (a field, a
   payload, an alias body) *)
let holds_once_diag ~span ~path name comp =
  Diag.make ~code:"once/in-container" ~span ~path
    ~fixes:[ { Diag.title = Printf.sprintf "declare it once: (type %s once ..)" (clip 40 name); applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "type `%s` holds the once type `%s` but is not declared once" (clip 40 name) (clip 60 comp))

(* once/in-container: a mutable field of any record holding a once type *)
let mutable_once_diag ~span ~path field comp =
  Diag.make ~code:"once/in-container" ~span ~path
    ~fixes:[ { Diag.title = "make the field immutable and rebuild the record"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "the mutable field `%s` cannot hold the once type `%s`" (clip 40 field) (clip 60 comp))

(* type/once-mismatch: an alias declared once whose expansion is not once (an alias names a type; it
   is once only through what it names) *)
let alias_once_diag ~span ~path name body =
  Diag.make ~code:"type/once-mismatch" ~span ~path
    ~fixes:[ { Diag.title = "drop `once`: an alias of a once type is once already"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "type `%s` is declared once, but it is an alias of `%s`, which is not once" (clip 40 name) (clip 60 body))

let rank = function
  | Private -> 0 | Once -> 1 | Shim _ -> 2 | Phantom _ -> 3 | Catch _ -> 4 | Paid _ -> 5 | Partial -> 6 | Effect_ambient -> 7 | Pure -> 8 | Countable -> 9 | Affine _ -> 10
  | Borrow _ -> 11 | Sendable -> 12 | Audit _ -> 13 | Target _ -> 14 | Lemma -> 15 | Provenance -> 16

let attr_shape =
  "once? (shim \"Path\")? (phantom tyvar+)? ((catch) | (catch string) | (catch cspec+))? (paid n)? (partial)? (effect ambient)? (pure)? (countable)? (affine tyvar+)? (borrow param+)? sendable? (audit \"reason\")? (target ocaml|melange)?"

(* A shim is pasted into the emitted OCaml as written, so it must be a plain path (07 §6): module
   components [A-Z][A-Za-z0-9_']* joined by '.', ending in an identifier [A-Za-z_][A-Za-z0-9_']*;
   or a parenthesised operator "( op )" of OCaml operator characters, optionally module-qualified
   ("Stdlib.( + )"). A space, parentheses or an application could hide a forbidden path from
   [forbidden_ocaml_path]. Prelude and user .nli files alike. *)
let plain_shim (p : string) =
  let idchar c = match c with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '\'' -> true | _ -> false in
  let opchar c = String.contains "!$%&*+-./:<=>?@^|~" c in
  let all f s = s <> "" && String.for_all f s in
  let modname s = all idchar s && match s.[0] with 'A' .. 'Z' -> true | _ -> false in
  let ident s = all idchar s && match s.[0] with 'A' .. 'Z' | 'a' .. 'z' | '_' -> true | _ -> false in
  let op s =
    let n = String.length s in
    n >= 5 && String.sub s 0 2 = "( " && String.sub s (n - 2) 2 = " )" && all opchar (String.sub s 2 (n - 4))
  in
  (* the operator may contain '.', so split the module prefix off before an operator first *)
  match String.index_opt p '(' with
  | Some i ->
      let prefix = String.sub p 0 i and rest = String.sub p i (String.length p - i) in
      op rest
      && (prefix = ""
         || (String.ends_with ~suffix:"." prefix
            && List.for_all modname (String.split_on_char '.' (String.sub prefix 0 (String.length prefix - 1)))))
  | None -> (
      match List.rev (String.split_on_char '.' p) with
      | last :: mods -> ident last && List.for_all modname mods
      | [] -> false)

(* A [type] item's shim is an OCaml type expression pasted where the type is printed: an applied type
   ("Eio_unix.Process.mgr_ty Eio.Resource.t"), with backticks and brackets allowed, so any non-empty
   one-line text without a double quote. [forbidden_ocaml_path] checks every path in it. *)
let type_shim_text (p : string) = String.trim p <> "" && not (String.contains p '"' || String.contains p '\n' || String.contains p '\r')

let attr_of ?(type_item = false) (a : Sexp.t) : (attr, Diag.t) result =
  let err () = Error (bad a attr_shape "unknown or malformed .nli attribute") in
  let str (s : Sexp.t) = match s.node with Atom (String, t) -> Sexp.string_value t | _ -> None in
  match a.node with
  | Atom (Ident, "sendable") -> Ok Sendable
  | Atom (Ident, "private") -> Ok Private
  | List (Paren, [ { node = Atom (Ident, "shim"); _ }; s ]) -> (
      match str s with
      | Some p when (if type_item then type_shim_text p else plain_shim p) -> Ok (Shim p)
      | Some _ when type_item ->
          Error (bad a "(shim \"OCaml type expression\")" "a type shim must be one line of OCaml type text without a double quote")
      | Some _ ->
          Error
            (bad a "(shim \"Module.name\") or (shim \"Module.( op )\")"
               "a shim must be a plain dotted path or a parenthesised operator (07 §6)")
      | None -> err ())
  | List (Paren, { node = Atom (Ident, "phantom"); _ } :: (_ :: _ as vs)) when type_item ->
      let names = List.filter_map Sexp.ident_name vs in
      if List.length names = List.length vs then Ok (Phantom names) else err ()
  | List (Paren, [ { node = Atom (Ident, "audit"); _ }; s ]) -> (
      match str s with
      | Some p -> (
          match Core_parse.reason_problem p with
          | None -> Ok (Audit p)
          | Some msg -> Error (Diag.make ~code:"parse/bad-form" ~span:s.span ~path:s.path ~expected:"(audit \"reason\")" msg))
      | None -> err ())
  | List (Paren, [ { node = Atom (Ident, "target"); _ }; { node = Atom (Ident, ("ocaml" | "melange" as t)); _ } ]) -> Ok (Target t)
  | List (Paren, [ { node = Atom (Ident, "partial"); _ } ]) -> Ok Partial
  | List (Paren, [ { node = Atom (Ident, "pure"); _ } ]) -> Ok Pure
  | List (Paren, [ { node = Atom (Ident, "countable"); _ } ]) -> Ok Countable
  | List (Paren, [ { node = Atom (Ident, "catch"); _ } ]) -> Ok (Catch `Opt)
  | List (Paren, [ { node = Atom (Ident, "catch"); _ }; { node = Atom (Ident, "string"); _ } ]) -> Ok (Catch `Str)
  (* [(catch int)] stays unknown; the specs of a typed row are stored raw, checked by [catch_check] *)
  | List (Paren, [ { node = Atom (Ident, "catch"); _ }; { node = Atom (Ident, c); _ } ]) when not (Core_parse.is_cap c) -> err ()
  | List (Paren, { node = Atom (Ident, "catch"); _ } :: (_ :: _ as specs)) ->
      let spec (x : Sexp.t) : catch_spec =
        match x.node with
        | Atom (Ident, c) -> (c, None, x.span)
        | List (Paren, [ { node = Atom (Ident, c); _ }; p ]) -> ( match str p with Some p -> (c, Some p, x.span) | None -> ("", None, x.span))
        | _ -> ("", None, x.span)
      in
      Ok (Catch (`Row (List.map spec specs)))
  | List (Paren, [ { node = Atom (Ident, "paid"); _ } ]) -> Ok (Paid 1)
  | List (Paren, { node = Atom (Ident, "paid"); _ } :: rest) -> (
      match rest with
      | [ { node = Atom (Int, n); _ } ] when (match int_of_string_opt n with Some k -> k >= 1 && k <= 1_000_000_000 | None -> false) -> Ok (Paid (int_of_string n))
      | [ { node = Atom (Int, _); _ } ] -> Error (bad a "(paid n)" "n must be between 1 and 1000000000")
      | _ -> Error (bad a "(paid n)" "`(paid n)` takes a positive int literal n (the units each call spends)"))
  | List (Paren, [ { node = Atom (Ident, "effect"); _ }; { node = Atom (Ident, "ambient"); _ } ]) -> Ok Effect_ambient
  | Atom (Ident, "once") when type_item -> Ok Once
  | List (Paren, { node = Atom (Ident, ("affine" | "borrow")); _ } :: _) when not type_item -> (
      match Core_parse.run (fun () -> Core_parse.affine_borrow a) with
      | Ok (Ast.Affine ns), [] -> Ok (Affine ns)
      | Ok (Ast.Borrow ns), [] -> Ok (Borrow ns)
      | Error d, _ | Ok _, d :: _ -> Error d
      | Ok _, [] -> err ())
  | _ -> err ()

let ( let* ) = Result.bind

let attrs_of ?type_item ~(whole : Sexp.t) ~allowed (l : Sexp.t list) : (attr list, Diag.t) result =
  let rec go prev acc = function
    | [] -> Ok (List.rev acc)
    | a :: rest ->
        let* x = attr_of ?type_item a in
        if not (allowed x) then Error (bad a attr_shape "attribute not allowed on this item")
        else if rank x <= prev then Error (bad a attr_shape "attributes out of order or repeated")
        else go (rank x) (x :: acc) rest
  in
  let* attrs = go (-1) [] l in
  let has_s = List.mem Sendable attrs and has_a = List.exists (function Audit r -> r <> "" | _ -> false) attrs in
  if has_s && not has_a then
    Error
      (Diag.make ~code:"send/missing-audit" ~span:whole.span ~path:whole.path ~expected:attr_shape
         ~fixes:[ { Diag.title = "add (audit \"reason\") after sendable"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
         "`sendable` must be followed by a non-empty (audit \"reason\")")
  else Ok attrs

(* ---------- send/forbidden-import ---------- *)

(* (this block sits ahead of the .nli checks: [catch_path_forbidden] reads it) *)

(* The OCaml modules that bypass the sendable analysis: Par is their only interface. Nl_rt and
   Nl_rt_eio are the runtime the prelude shims (the trusted base); a user .nli re-binding them could
   give Par's primitives a plain arrow. A user .nli may not shim into Atomic either: the prelude
   Atomic, whose make/set carry (sendable a), is the interface (07 G-Atomic). *)
let forbidden_heads = [ "Domain"; "Domainslib"; "Thread" ]
(* Nl_rt_regex would build a Regex.t from run-time text past regex/non-literal, and Re parses pattern
   text at run time; Regex is their only interface. The list also holds every other OCaml regex library
   that parses pattern text at run time and can raise: in module mode the host's dune decides what links,
   so none of them is unlinkable there. A forbidden head of a user .nli shim only; the compiler's own use
   of Str is untouched *)
let regex_shim_heads =
  [ "Nl_rt_regex"; "Re"; "Str"; "Pcre"; "Pcre2"; "Re2"; "Re_perl"; "Re_pcre"; "Re_posix"; "Re_str"; "Re_emacs"; "Re_glob" ]
(* the client-capable TLS heads. Nl_rt_https would build an Https.origin past https/non-literal-origin
   (or a request past the header rules), and the TLS libraries would build an unverified client; Https is their only
   interface. The cohttp server surface (Http, Cohttp, Cohttp_eio, Httpaf) stays shimmable *)
(* the installed and well-known OCaml TLS-client libraries too (in module mode the host's dune decides
   what links, as for the regex heads above) *)
let tls_shim_heads =
  [ "Nl_rt_https"; "Nl_rt_tls"; "Tls"; "Tls_eio"; "X509"; "Ca_certs"; "Mirage_crypto_rng"; "Mirage_crypto_rng_unix";
    "Ssl"; "Async_ssl"; "Lwt_ssl"; "Tls_lwt"; "Tls_async"; "Tls_mirage"; "Conduit_lwt_unix"; "Conduit_async";
    "Conduit_lwt_tls" ]
(* the raw SQL drivers. A query text is checked from a literal (sql/non-literal); Nl_rt_sql_io.M is Pgx.S
   in full (and its connect with arguments omitted reads the PG variables), the others run untyped text.
   The typed runtime heads Nl_rt_sql, Nl_rt_mssql, Nl_rt_tds stay shimmable, and so does Sqlite3 (an
   embedded file database: the literal rule covers nl's typed Postgres and MSSQL surface only) *)
let sql_shim_heads =
  [ "Nl_rt_sql_io"; "Pgx"; "Pgx_unix"; "Pgx_async"; "Pgx_lwt"; "Pgx_lwt_unix"; "Postgresql"; "Mysql"; "Caqti_eio";
    "Caqti_eio_unix"; "Caqti_blocking"; "Caqti_lwt"; "Caqti_lwt_unix"; "Caqti_async"; "Caqti_request"; "Caqti_type" ]
let forbidden_shim_heads =
  forbidden_heads @ [ "Nl_rt"; "Nl_rt_eio"; "Atomic"; "Obj"; "Marshal"; "Parsing" ] @ regex_shim_heads @ tls_shim_heads @ sql_shim_heads
(* a top-level Stdlib value that casts as Obj does (input_value : in_channel -> 'a); a dotless shim of it
   is read bare too (the emitter prints a dotless shim bare after an open) *)
let forbidden_shim_values = [ "input_value" ]
(* the stdlib modules whose values cast with no hand OCaml (Obj.magic, Marshal.from_string,
   Parsing.peek_val : parser_env -> int -> 'a, Parsing.yyparse; a record literal of Parsing.parse_tables), from a scan
   of the OCaml 5.2 stdlib interfaces for vals whose result variable is in no argument; and every Camlinternal* module
   (the compiler's internals: CamlinternalOO, CamlinternalLazy, CamlinternalFormat, CamlinternalFormatBasics,
   CamlinternalMod) *)
let cast_heads = [ "Obj"; "Marshal"; "Parsing" ]
let camlinternal h = String.length h > 12 && String.starts_with ~prefix:"Camlinternal" h
let forbidden_shim_head h = List.mem h forbidden_shim_heads || camlinternal h
let forbidden_eio = [ "Domain_manager"; "Executor_pool" ]

(* component-2 paths in the Eio.Domain_manager style: the cohttp clients and Tds_tls; their heads stay
   legal (10 §4 keeps Nl_rt_tds shimmable). The Nl_rt_tds.Tds_tls ban closes the generic TLS-over-flow wrap only;
   Mssql.Trust-any stays a deliberate prelude knob (mssql.nli) *)
let forbidden_client_paths =
  [ ("Cohttp_eio", "Client"); ("Cohttp_lwt_unix", "Client"); ("Cohttp_async", "Client"); ("Nl_rt_tds", "Tds_tls") ]

(* the raw-text executors under the admitted typed runtime heads *)
let sql_client_paths = [ ("Nl_rt_sql", "exec_batch"); ("Nl_rt_mssql", "exec_batch"); ("Nl_rt_mssql", "describe_rows") ]
(* Eio_unix.run_in_systhread under the admitted Nl_rt_sql head runs a user closure on a systhread,
   the escape Par exists to stop; refused with the Par reason *)
let runtime_paths = [ ("Nl_rt_sql", "protected_systhread") ]
let forbidden_paths = forbidden_client_paths @ sql_client_paths @ runtime_paths

(* an nl module path naming one of them: [Domain], [Domainslib.X], [Eio.Domain_manager] *)
let forbidden_module (path : string list) =
  match path with
  | m :: _ when List.mem m forbidden_heads -> true
  | "Eio" :: m :: _ when List.mem m forbidden_eio -> true
  | _ -> false

(* split [s] at every occurrence of [sep] (non-empty) *)
let split_on_string ~sep s =
  let n = String.length sep and len = String.length s in
  let rec go start i acc =
    if i + n > len then List.rev (String.sub s start (len - start) :: acc)
    else if String.sub s i n = sep then go (i + n) (i + n) (String.sub s start (i - start) :: acc)
    else go start (i + 1) acc
  in
  go 0 0 []

(* the components of an OCaml path, canonical: dune's [Lib__M] module encoding is split
   ([Stdlib__Domain.spawn] is [Stdlib.Domain.spawn]) and leading [Stdlib.]s are dropped *)
let canonical_components (p : string) =
  let cs = List.concat_map (split_on_string ~sep:"__") (String.split_on_char '.' p) |> List.filter (fun c -> c <> "") in
  let rec strip = function "Stdlib" :: (_ :: _ as rest) -> strip rest | cs -> cs in
  strip cs

let canonical_ocaml_path p = String.concat "." (canonical_components p)

let catch_kind_of attrs = List.find_map (function Catch k -> Some k | _ -> None) attrs

(* an arrow occurs in [t]; [fn_type mods n] says the type [mods.n] holds one in its definition (the
   file's own type, a prelude type or another module's: {!fn_type_of}). The prelude's [Seq.t] and
   [Gen.t] hold a closure in their OCaml value *)
let rec has_arrow ~fn_type (t : Ast.ty) =
  match t with
  | TArrow _ -> true
  | TName ([ ("Seq" | "Gen") ], "t", _) -> true
  | TVar n -> fn_type [] n (* the parser reads an unapplied lowercase type name as a TVar *)
  | TName (mods, n, args) -> fn_type mods n || List.exists (has_arrow ~fn_type) args
  | TTuple ts -> List.exists (has_arrow ~fn_type) ts
  | TRefine (_, b, _) | TSendable b -> has_arrow ~fn_type b
  | TResult (a, RowType e) -> has_arrow ~fn_type a || has_arrow ~fn_type e
  | TResult (a, Row r) -> has_arrow ~fn_type a || List.exists (fun (_, ts) -> List.exists (has_arrow ~fn_type) ts) r

(* the type names (as written) the file's items declare *)
let declared_type_names items = List.filter_map (function NType { name; _ } -> Some name | NVal _ -> None) items

(* the file's type items whose definition holds an arrow, directly or through another of them; an
   opaque one whose shim text holds [->] is one (its OCaml value is a function). [outside mods n]
   answers for a type name the file does not declare; by default none holds one. *)
let fn_types ?(outside = fun _ _ -> false) items =
  let declared = declared_type_names items in
  let defs = List.filter_map (function NType { name; def = Some d; _ } -> Some (name, d) | _ -> None) items in
  let arrow_shim p = Str.string_match (Str.regexp ".*->") p 0 in
  let opaque =
    List.filter_map
      (function
        | NType { name; def = None; attrs; _ } when List.exists (function Shim p -> arrow_shim p | _ -> false) attrs -> Some name
        | _ -> None)
      items
  in
  let tys : Ast.tydef -> Ast.ty list = function
    | Variant (cs, _) -> List.concat_map snd cs
    | Record fs -> List.map (fun (f : Ast.field) -> f.fty) fs
    | Alias t -> [ t ]
    | Gadt gs -> List.concat_map (fun (g : Ast.gctor) -> List.map snd g.gargs) gs (* an index stores no value *)
  in
  let rec fix set =
    let fn_type mods n =
      let k = String.concat "." (mods @ [ n ]) in
      if List.mem k declared then List.mem k set else outside mods n
    in
    let set' = opaque @ List.filter_map (fun (n, d) -> if List.exists (has_arrow ~fn_type) (tys d) then Some n else None) defs in
    if List.length set' = List.length set then set else fix set'
  in
  fix opaque

(* a refinement wraps the final result (not an arrow) of a written type: the quota error (paid) or a
   catch row's [Error] (built by the wrapper) could not satisfy it *)
let rec refined_result (t : Ast.ty) =
  match t with TArrow (_, r) -> refined_result r | TRefine (_, b, _) -> (not (is_arrow b)) || refined_result b | _ -> false
and is_arrow (t : Ast.ty) = match t with TArrow _ -> true | TRefine (_, b, _) -> is_arrow b | _ -> false

(* a path tag's OCaml path that may not be caught: [`Propagates] when its last component is one of
   {!Catch_table.propagating} (an abort, a cancellation, a bug, or an exception wrapping another);
   [`Module] when it is under a forbidden module: a runtime, parallelism, Obj, Atomic, Sys, Stdlib, Fun,
   Eio.Cancel or Eio.Exn head (dune-encoded [Stdlib__*] and [Eio__*] refused before canonicalising) *)
let catch_path_forbidden (p : string) =
  let raw = String.split_on_char '.' p in
  let starts pre h = String.starts_with ~prefix:pre h in
  let raw_head =
    match raw with
    | h :: _ -> h = "Stdlib" || starts "Stdlib__" h || starts "Nl_rt" h || starts "Eio__" h || h = "Sys" || h = "Fun"
    | [] -> false
  in
  let canonical =
    match canonical_components p with
    | h :: _ :: _ when forbidden_shim_head h || List.mem h [ "Sys"; "Stdlib"; "Fun" ] -> true
    | "Eio" :: ("Cancel" | "Exn") :: _ -> true
    | "Eio" :: m :: _ when List.mem m forbidden_eio -> true
    | h :: m :: _ when List.mem (h, m) forbidden_paths -> true
    | _ -> false
  in
  match List.rev raw with
  | l :: _ when List.mem l Catch_table.propagating -> Some `Propagates
  | _ -> if raw_head || canonical then Some `Module else None

(* a path tag's OCaml path: module components and a capitalised exception name, at least two *)
let catch_path_ok (p : string) =
  let modname c =
    c <> "" && (match c.[0] with 'A' .. 'Z' -> true | _ -> false)
    && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) c
  in
  match String.split_on_char '.' p with _ :: _ :: _ as cs -> List.for_all modname cs | _ -> false

(* the first malformed spec, in spec order: its reason and its span. A path spec is checked: a path; a
   table exception (any spelling); a forbidden one; its tag a table tag (the path is another exception,
   so the tag must change); a repeated path. *)
let catch_spec_error (specs : catch_spec list) =
  let undash t = String.map (function '-' -> '_' | c -> c) t in
  let one seen (t, p, _) =
    if t = "" then Some "a spec is `Tag` or `(Tag \"Module.Exn\")`"
    else if not (Core_parse.is_cap t) then Some (Printf.sprintf "`%s` is not a tag; a tag is capitalised" (clip 40 t))
    else if List.exists (fun (t', _, _) -> t' = t) seen then Some (Printf.sprintf "`%s` is listed twice" (clip 40 t))
    else
      match List.find_opt (fun (t', _, _) -> Mlname.ctor t' = Mlname.ctor t) seen with
      | Some (t', _, _) -> Some (Printf.sprintf "`%s` and `%s` are one tag" (clip 40 t') (clip 40 t))
      | None -> (
          match p with
          | None -> (
              if List.mem t Catch_table.propagating then Some (Printf.sprintf "`%s` must propagate; it cannot be caught" t)
              else
                match (Catch_table.find t, Catch_table.find (undash t)) with
                | Some _, _ -> None
                | None, Some e -> Some (Printf.sprintf "use `%s`" e.tag)
                | None, None ->
                    Some (Printf.sprintf "`%s` is not a known exception; name it by path, `(%s \"Module.Exn\")`" (clip 40 t) (clip 40 t)))
          | Some p -> (
              if not (catch_path_ok p) then Some (Printf.sprintf "`%s` is not a path `Module.Exn`" (clip 60 p))
              else
                match Catch_table.of_exn (canonical_ocaml_path p) with
                | Some e -> Some (Printf.sprintf "`%s` is a known exception; use the known tag `%s`" (clip 60 p) e.tag)
                | None -> (
                    match (catch_path_forbidden p, Catch_table.find (undash t)) with
                    | Some `Propagates, _ -> Some (Printf.sprintf "`%s` must propagate; it cannot be caught" (clip 60 p))
                    | Some `Module, _ -> (
                        (* a raw Stdlib head on a path that is fine without it *)
                        let c = canonical_ocaml_path p in
                        let stdlib_head = match String.split_on_char '.' p with h :: _ -> h = "Stdlib" || String.starts_with ~prefix:"Stdlib__" h | [] -> false in
                        if stdlib_head && catch_path_ok c && catch_path_forbidden c = None then
                          Some (Printf.sprintf "`%s` names Stdlib; write it without `Stdlib`: `%s`" (clip 60 p) (clip 60 c))
                        else Some (Printf.sprintf "`%s` is under a forbidden module; it cannot be caught" (clip 60 p)))
                    | None, Some e ->
                        Some (Printf.sprintf "`%s` is the tag of `%s`; give `%s` another tag" (clip 30 t) e.exn (clip 50 p))
                    | None, None ->
                        if List.exists (fun (_, p', _) -> p' = Some p) seen then Some (Printf.sprintf "`%s` is listed twice" (clip 60 p)) else None)))
  in
  let rec go seen = function
    | [] -> None
    | ((_, _, sp) as x) :: rest -> ( match one seen x with Some r -> Some (r, sp) | None -> go (seen @ [ x ]) rest)
  in
  go [] specs

let catch_base_types = [ "int"; "string"; "bool"; "float"; "char"; "unit" ]

(* pure; a function; the specs; the written row equals the specs' row as a set (table payloads exact; a
   path tag's payloads base types or opaque types of the file); no refinement on the whole result; with
   an arrow-holding parameter, no tag nl code can raise (nli/catch-callback). No arm can match an abort,
   overflow, out-of-memory or cancellation. [(paid n)] is paid_check's. *)
let row_check ~fn_type ~opaque ~exn_opaque ~name ~ty ~attrs ~span ~path (specs : catch_spec list) =
  let bad ?(code = "nli/catch-shape") expected msg = Some (Diag.make ~code ~span ~path ~expected msg) in
  let name = clip 40 name in
  let rec spine (t : Ast.ty) = match t with TArrow (ps, r) -> let qs, f = spine r in (List.map snd ps @ qs, f) | TRefine (_, b, _) -> spine b | t -> ([], t) in
  let params, final = spine ty in
  let written = match final with TResult (_, Row r) -> Some r | _ -> None in
  let base_payload (t : Ast.ty) = match t with TName ([], b, []) | TVar b -> List.mem b catch_base_types | _ -> false in
  let rec payload_ok (t : Ast.ty) =
    base_payload t || match t with TVar n -> opaque n | TName ([], n, args) -> opaque n && List.for_all payload_ok args | _ -> false
  in
  (* the row the specs imply, sorted; a path tag with the payloads written for it, if any *)
  let expected () =
    let entry (t, p, _) =
      let payload =
        match p with
        | None -> ( match Catch_table.find t with Some e -> e.payload | None -> [])
        | Some _ -> (
            (* a path tag the row lacks prints [(Q …)], its payloads unknown here *)
            match Option.bind written (List.assoc_opt t) with Some ts -> List.map Ast.ty_text ts | None -> [ "\xe2\x80\xa6" ])
      in
      (t, payload)
    in
    let item (t, ps) = if ps = [] then t else "(" ^ String.concat " " (t :: ps) ^ ")" in
    "(| " ^ String.concat " " (List.map item (List.sort (fun (a, _) (b, _) -> String.compare a b) (List.map entry specs))) ^ ")"
  in
  let shape_msg () =
    clip 160 (Printf.sprintf "`%s` has a catch row; its result must be written `(result T %s)`" name (expected ()))
  in
  let tags = List.map (fun (t, _, _) -> t) specs in
  let row_matches r =
    let wtags = List.map fst r in
    List.length wtags = List.length (List.sort_uniq String.compare wtags)
    && List.sort String.compare wtags = List.sort String.compare tags
    && List.for_all
         (fun (t, p, _) ->
           match p with
           | Some _ -> true
           | None -> (
               match (Catch_table.find t, List.assoc_opt t r) with
               | Some e, Some ts -> List.map (fun b -> Ast.TName ([], b, [])) e.payload = ts
               | _ -> false))
         specs
  in
  let bad_payload r =
    List.find_map
      (fun (t, p, _) ->
        match p with
        | None -> None
        | Some _ -> Option.bind (List.assoc_opt t r) (fun ts -> Option.map (fun x -> (t, x)) (List.find_opt (fun x -> not (payload_ok x)) ts)))
      specs
  in
  (* a path tag's payload whose OCaml type is exn (a wrapping exception) *)
  let rec mentions_exn (t : Ast.ty) = match t with TVar n -> exn_opaque n | TName ([], n, args) -> exn_opaque n || List.exists mentions_exn args | _ -> false in
  let exn_payload r =
    List.exists (fun (t, p, _) -> p <> None && match List.assoc_opt t r with Some ts -> List.exists mentions_exn ts | None -> false) specs
  in
  let raised = List.filter (fun t -> List.mem t Catch_table.callback_tags) tags in
  match ty with
  | _ when List.mem Pure attrs -> bad attr_shape "a value that raises is not pure"
  | TArrow _ -> (
      match catch_spec_error specs with
      | Some (r, sp) ->
          Some (Diag.make ~code:"nli/catch-shape" ~span:sp ~path ~expected:"(catch cspec+), cspec = Tag | (Tag \"Module.Exn\")" (clip 160 ("`(catch \xe2\x80\xa6)`: " ^ r)))
      | None -> (
          match written with
          | Some r when row_matches r -> (
              match bad_payload r with
              | Some (t, x) ->
                  bad "an nl base type or an opaque type of this .nli"
                    (clip 160
                       (Printf.sprintf "`%s` has a catch row; the payload `%s` of `%s` must be a base type or an opaque type of this .nli" (clip 32 name)
                          (clip 20 (Ast.ty_text x)) (clip 20 t)))
              | None when exn_payload r -> bad "an nl base type or an opaque type of this .nli" "a payload of type exn could carry an abort"
              | None when refined_result ty -> bad "(result {x : T | p} (| \xe2\x80\xa6))" (Printf.sprintf "`%s` has a catch row; refine the Ok payload, not the result" name)
              | None when raised <> [] && List.exists (has_arrow ~fn_type) params ->
                  bad ~code:"nli/catch-callback" "a row without Failure, Invalid_argument, Division_by_zero and Sys_error"
                    (clip 160 @@ Printf.sprintf "`%s` takes a function; %s could come from nl code inside it" name
                       (String.concat "/" (List.map (fun t -> "`" ^ t ^ "`") raised)))
              | None -> None)
          | _ -> bad "(result T (| ErrCtor+))" (shape_msg ())))
  | _ -> bad "(-> argty+ type)" (Printf.sprintf "`%s` has a catch row; it must be a function" name)

(* a [(catch)] value is a function whose final result is written [(option T)] ([(result T string)] for
   [(catch string)]), that is not [(pure)] and takes no function anywhere in its parameters: the
   wrapper's [exception _] would also catch nl's own aborts raised in a callback. Checked in this order:
   pure, a function, no function parameter, the result. *)
let catch_check ~fn_type ~opaque ~exn_opaque = function
  | NType _ -> None
  | NVal { name; ty; attrs; span; path } -> (
      let bad expected msg = Some (Diag.make ~code:"parse/bad-form" ~span ~path ~expected msg) in
      match catch_kind_of attrs with
      | None -> None
      | Some (`Row specs) -> row_check ~fn_type ~opaque ~exn_opaque ~name ~ty ~attrs ~span ~path specs
      | Some ((`Opt | `Str) as k) -> (
          let declared = match k with `Opt -> "(catch)" | `Str -> "(catch string)" in
          let rec spine (t : Ast.ty) = match t with TArrow (ps, r) -> let qs, f = spine r in (List.map snd ps @ qs, f) | TRefine (_, b, _) -> spine b | t -> ([], t) in
          let params, final = spine ty in
          let shaped =
            match (k, final) with
            | `Opt, TName ([], "option", [ _ ]) -> true
            | `Str, TResult (_, RowType (TName ([], "string", []))) -> true
            | _ -> false
          in
          match ty with
          | _ when List.mem Pure attrs -> bad attr_shape "a value that raises is not pure"
          | TArrow _ when List.exists (has_arrow ~fn_type) params ->
              bad "(-> argty+ type) with no function in an argument"
                (Printf.sprintf "`%s` is declared `%s`; it cannot take a function (nl code inside it must be able to abort)" name declared)
          | TArrow _ when shaped -> None
          | TArrow _ ->
              let want = match k with `Opt -> "(option T)" | `Str -> "(result T string)" in
              bad want (Printf.sprintf "`%s` is declared `%s`; its result must be written `%s`" name declared want)
          | _ -> bad "(-> argty+ type)" (Printf.sprintf "`%s` is declared `%s`; it must be a function" name declared)))

let paid_of attrs = List.find_map (function Paid n -> Some n | _ -> None) attrs

(* the file declares a type item spelled [Quota.t]: [Quota.t] in its signatures is then not the prelude's *)
let declares_quota items = List.exists (function NType { name = "Quota.t"; _ } -> true | _ -> false) items

(* a [(paid n)] value is a function whose first parameter is [(~quota : Quota.t)],
   the prelude's (a quota-only arrow's shim takes unit, as any all-labelled arrow's), and whose final
   result, through refinements of the arrows, is written [(result T string)] with no refinement of its own
   (the quota error could not satisfy it; refine the Ok payload instead). Not [(pure)]; with [(catch)] its result is an option.
   Syntactic over the written type, like [catch_check]; [local_quota]: the file declares its own [Quota.t]. *)
let paid_check ~local_quota = function
  | NType _ -> None
  | NVal { name; ty; attrs; span; path } -> (
      let bad msg = Some (Diag.make ~code:"nli/paid-shape" ~span ~path ~expected:"(-> (~quota : Quota.t) argty* (result T string))" msg) in
      match paid_of attrs with
      | None -> None
      | Some _ -> (
          let rec spine (t : Ast.ty) = match t with TArrow (ps, r) -> let qs, f = spine r in (ps @ qs, f) | TRefine (_, b, _) -> spine b | t -> ([], t) in
          let params, final = spine ty in
          (* a refinement wrapping the final result (not an arrow), {!refined_result} *)
          let shaped =
            match (params, final) with
            | (Some "~quota", TName ([ "Quota" ], "t", [])) :: _, TResult (_, RowType (TName ([], "string", []))) -> true
            | _ -> false
          in
          match catch_kind_of attrs with
          | _ when List.mem Pure attrs -> bad "a paid value is not pure"
          | Some `Opt -> bad "(paid) with (catch): the result is an option, not a result"
          (* the quota error is a string; a typed row is not supported *)
          | Some (`Row _) -> bad "(paid n) with a typed catch row: (paid) needs (catch string)"
          | _ when local_quota -> bad (Printf.sprintf "`%s` is declared `(paid n)`; Quota.t here must be the prelude's" (clip 40 name))
          | _ when shaped && refined_result ty ->
              bad
                (Printf.sprintf "`%s` is declared `(paid n)`; its result carries a refinement the quota error cannot satisfy; refine the Ok payload instead"
                   (clip 40 name))
          | _ when shaped -> None
          | _ ->
              bad
                (Printf.sprintf "`%s` is declared `(paid n)`; its type is `(-> (~quota : Quota.t) P\xe2\x80\xa6 (result T string))`"
                   (clip 40 name))))

(* The provenance audit. T = [Req.text], [Secret.t] (tainted), M = [Html.t], [Url.t] (minted). Over the curried
   spine of a user [.nli] val (a non-arrow val has no parameters): refused without [(audit "reason")]
   when (a) some T occurs anywhere in a parameter and a string-like type occurs in the final result at
   any depth, in a parameter under an arrow (a callback that receives a string), or in a writable
   parameter position; (b) some M occurs in the final result at any depth, or in a parameter under an
   arrow; (c) see {!provenance_shape} (the tainted-opaque fixpoint and conversion witness); (d) and (e),
   laundering through a type variable, and (f), a [Sql.query], [Regex.t] or Https result built from text,
   are checked by their own walks below (11 §6). Syntactic over the written types, like [catch_check];
   [sendable] and refinements are looked through; same-file types are followed by a fixpoint
   ([leaf_types]) with the leaf in place of an arrow. *)
(* the immediate subterms of a type, in written order (an arrow's parameters, then its result; a
   result's payload, then its error row), and the type rebuilt with [f] applied to each of them *)
let children (t : Ast.ty) : Ast.ty list =
  match t with
  | TVar _ -> []
  | TArrow (ps, r) -> List.map snd ps @ [ r ]
  | TName (_, _, args) -> args
  | TTuple ts -> ts
  | TRefine (_, b, _) | TSendable b -> [ b ]
  | TResult (a, RowType e) -> [ a; e ]
  | TResult (a, Row r) -> a :: List.concat_map snd r

let map_children f (t : Ast.ty) : Ast.ty =
  match t with
  | TVar _ -> t
  | TArrow (ps, r) -> TArrow (List.map (fun (l, p) -> (l, f p)) ps, f r)
  | TName (m, n, args) -> TName (m, n, List.map f args)
  | TTuple ts -> TTuple (List.map f ts)
  | TRefine (a, b, c) -> TRefine (a, f b, c)
  | TSendable b -> TSendable (f b)
  | TResult (a, RowType e) -> TResult (f a, RowType (f e))
  | TResult (a, Row r) -> TResult (f a, Row (List.map (fun (l, ts) -> (l, List.map f ts)) r))

let rec ty_exists ~leaf ~via (t : Ast.ty) =
  let go = ty_exists ~leaf ~via in
  match t with
  | TArrow (ps, r) -> List.exists (fun (_, p) -> go p) ps || go r
  | TVar n -> leaf [] n || via n
  | TName (mods, n, args) -> leaf mods n || (mods = [] && via n) || List.exists go args
  | TTuple ts -> List.exists go ts
  | TRefine (_, b, _) | TSendable b -> go b
  | TResult (a, RowType e) -> go a || go e
  | TResult (a, Row r) -> go a || List.exists (fun (_, ts) -> List.exists go ts) r

(* [leaf] occurs in [t] under an arrow. [via_any n]: the file's type [n] reaches [leaf] anywhere in its
   definition (counts when [n] sits under an arrow); [via_under n]: its definition holds [leaf] under an arrow *)
let rec ty_under ~leaf ~via_any ~via_under ~under (t : Ast.ty) =
  let go = ty_under ~leaf ~via_any ~via_under in
  match t with
  | TArrow (ps, r) -> List.exists (fun (_, p) -> go ~under:true p) ps || go ~under:true r
  | TVar n -> (under && (leaf [] n || via_any n)) || via_under n
  | TName (mods, n, args) ->
      (under && leaf mods n) || (mods = [] && ((under && via_any n) || via_under n)) || List.exists (go ~under) args
  | TTuple ts -> List.exists (go ~under) ts
  | TRefine (_, b, _) | TSendable b -> go ~under b
  | TResult (a, RowType e) -> go ~under a || go ~under e
  | TResult (a, Row r) -> go ~under a || List.exists (fun (_, ts) -> List.exists (go ~under) ts) r

(* the file's type items whose definition reaches a [leaf] type, directly or through another of them
   (first component), and those that hold one under an arrow (second) *)
let leaf_types ~leaf items =
  let defs = List.filter_map (function NType { name; def = Some d; _ } -> Some (name, d) | _ -> None) items in
  let tys : Ast.tydef -> Ast.ty list = function
    | Variant (cs, _) -> List.concat_map snd cs
    | Record fs -> List.map (fun (f : Ast.field) -> f.fty) fs
    | Alias t -> [ t ]
    | Gadt gs -> List.concat_map (fun (g : Ast.gctor) -> List.map snd g.gargs) gs
  in
  let rec fix step set =
    let set' = List.filter_map (fun (n, d) -> if List.exists (step set) (tys d) then Some n else None) defs in
    if List.length set' = List.length set then set else fix step set'
  in
  let any = fix (fun set -> ty_exists ~leaf ~via:(fun n -> List.mem n set)) [] in
  let under =
    fix (fun set -> ty_under ~under:false ~leaf ~via_any:(fun n -> List.mem n any) ~via_under:(fun n -> List.mem n set)) []
  in
  (any, under)

(* every arrow subterm of [t] (nested ones too) *)
let rec arrows (t : Ast.ty) =
  match t with
  | TArrow (ps, r) -> t :: (List.concat_map (fun (_, p) -> arrows p) ps @ arrows r)
  | TVar _ -> []
  | TName (_, _, args) -> List.concat_map arrows args
  | TTuple ts -> List.concat_map arrows ts
  | TRefine (_, b, _) | TSendable b -> arrows b
  | TResult (a, RowType e) -> arrows a @ arrows e
  | TResult (a, Row r) -> arrows a @ List.concat_map (fun (_, ts) -> List.concat_map arrows ts) r

(* the unqualified type names written in [t] *)
let rec ty_names (t : Ast.ty) =
  match t with
  | TArrow (ps, r) -> List.concat_map (fun (_, p) -> ty_names p) ps @ ty_names r
  | TVar n -> [ n ]
  | TName (mods, n, args) -> (if mods = [] then [ n ] else []) @ List.concat_map ty_names args
  | TTuple ts -> List.concat_map ty_names ts
  | TRefine (_, b, _) | TSendable b -> ty_names b
  | TResult (a, RowType e) -> ty_names a @ ty_names e
  | TResult (a, Row r) -> ty_names a @ List.concat_map (fun (_, ts) -> List.concat_map ty_names ts) r

(* the string-like leaves. The immutable ones may sit in a direct parameter (also
   inside an immutable container); the mutable ones, and a writable or unknown type applied to a
   string-like argument, count in a parameter at any depth: a stub could write the text into them. *)
let imm_string_like mods n =
  match (mods, n) with [], ("string" | "char") | [ "Yojson"; "Safe" ], ("t" | "view") | [ "Yojson"; "Basic" ], ("t" | "view") | [ "Sexp" ], "t" -> true | _ -> false

let mut_string_like mods n = match (mods, n) with ([ "Buffer" ] | [ "Bytes" ]), "t" | [ "Format" ], "formatter" -> true | _ -> false
let string_like mods n = imm_string_like mods n || mut_string_like mods n
let immutable_container mods n = match (mods, n) with [], ("list" | "option" | "result" | "iarray") | [ "Seq" ], "t" -> true | _ -> false

(* [t], a parameter, holds [sink] where a stub could write it (outside arrows, which [ty_under]
   covers): a mutable string-like leaf, a file type in [mut], or an application of a head that is
   neither an immutable container nor one of the file's own (non-opaque) types to an argument that
   reaches [sink] ([reach]) *)
let rec writable ~reach ~mut ~defined (t : Ast.ty) =
  let go = writable ~reach ~mut ~defined in
  match t with
  | TArrow _ -> false
  | TVar n -> mut n
  | TName (mods, n, args) ->
      mut_string_like mods n
      || (mods = [] && mut n)
      || (args <> [] && (not (immutable_container mods n)) && (not (mods = [] && defined n)) && List.exists reach args)
      || List.exists go args
  | TTuple ts -> List.exists go ts
  | TRefine (_, b, _) | TSendable b -> go b
  | TResult (a, RowType e) -> go a || go e
  | TResult (a, Row r) -> go a || List.exists (fun (_, ts) -> List.exists go ts) r

(* the argument lists of every application of the file's type [o] in [t] *)
let rec apps o (t : Ast.ty) =
  match t with
  | TArrow (ps, r) -> List.concat_map (fun (_, p) -> apps o p) ps @ apps o r
  | TVar _ -> []
  | TName (mods, n, args) -> (if mods = [] && n = o && args <> [] then [ args ] else []) @ List.concat_map (apps o) args
  | TTuple ts -> List.concat_map (apps o) ts
  | TRefine (_, b, _) | TSendable b -> apps o b
  | TResult (a, RowType e) -> apps o a @ apps o e
  | TResult (a, Row r) -> apps o a @ List.concat_map (fun (_, ts) -> List.concat_map (apps o) ts) r

(* The shape half of the rule: [Some msg] when a val's written type needs [(audit "reason")],
   whatever its attributes. It covers the string-like set and the writable out-parameters;
   for [Secret.t], [Req.text] is a sink too; and the per-file tainted-opaque fixpoint: an
   opaque type of the file in the result of an item with T in its parameters, or applied to T, is
   tainted in that file, so an item from it to a string-like is a launder; and an opaque type of the
   file applied to both T and a string-like is a conversion witness. *)
(* the prelude's transparent types whose definition reaches request text (first) or [Secret.t] (second),
   transitively across prelude modules and at any polarity, by qualified name. Clause (a) counts each as
   a tainted leaf at its occurrence's polarity. Opaque prelude types ([Req.t]) are not in it. Set once
   the prelude parser exists (below [parse]). *)
let prelude_tainted : (string list * string list) Lazy.t ref = ref (lazy ([], []))

(* prelude OPAQUE types whose shim's OCaml type carries request text (first) or a [Secret.t] (second). A
   hand OCaml stub sees the concrete type, so each is a tainted leaf of clause (a) at its occurrence's
   polarity, as [Req.text]/[Secret.t] are. Checked and left off: Web.response (strings nl wrote;
   response-body-of reads it), Https.response (the remote server's answer), Deploy.settings (a password
   variable NAME), Route.params/param/field/t/arm (codecs and handlers, no text), Sql.row (server data). *)
let prelude_opaque_tainted =
  ( [ "Web.request" (* Nl_rt_web.request: the client's target, query, headers and body *);
      "Sql.value" (* Nl_rt.Sql.value: Req.text-to-sql puts request text in it *) ],
    [ "Https.request" (* Nl_rt_https.request: its secrets list holds Secret.t text *);
      "Sql.config" (* Nl_rt_sql.config: the password make-config took as a Secret.t *);
      "Mssql.config" (* Nl_rt_mssql.config: the password make-config took as a Secret.t *) ] )

let provenance_shape items =
  (* a same-file dotted type ([(type Sub.t ..)]) is declared as "Sub.t" but a use reads
     [TName (["Sub"], "t", _)], and every same-file test below matches [mods = []]; the uses are rewritten
     to the declared name first (as the once and fn-type checks look names up, below) *)
  let dotted = List.filter_map (function NType { name; _ } when String.contains name '.' -> Some name | _ -> None) items in
  let rec norm (t : Ast.ty) : Ast.ty =
    match t with
    | TName (mods, n, args) when mods <> [] && List.mem (String.concat "." (mods @ [ n ])) dotted ->
        TName ([], String.concat "." (mods @ [ n ]), List.map norm args)
    | t -> map_children norm t
  in
  let norm_field (f : Ast.field) = { f with fty = norm f.fty } in
  let norm_def : Ast.tydef -> Ast.tydef = function
    | Variant (cs, inl) -> Variant (List.map (fun (c, ts) -> (c, List.map norm ts)) cs, List.map (fun (c, fs) -> (c, List.map norm_field fs)) inl)
    | Record fs -> Record (List.map norm_field fs)
    | Alias t -> Alias (norm t)
    | Gadt gs -> Gadt (List.map (fun (g : Ast.gctor) -> { g with gargs = List.map (fun (x, t) -> (x, norm t)) g.gargs; gresult = norm g.gresult }) gs)
  in
  let norm = if dotted = [] then Fun.id else norm in
  let items =
    if dotted = [] then items
    else List.map (function NVal v -> NVal { v with ty = norm v.ty } | NType ({ def = Some d; _ } as t) -> NType { t with def = Some (norm_def d) } | it -> it) items
  in
  (* Req.json and its view are request text too; so is the writer fragment Req.json-out *)
  let is_req mods n = mods = [ "Req" ] && List.mem n [ "text"; "json"; "json-view"; "json-out" ] and is_secret mods n = mods = [ "Secret" ] && n = "t" in
  (* Req.json-out is minted too (only the prelude writers build a JSON fragment) *)
  let is_minted mods n = (mods = [ "Html" ] && n = "t") || (mods = [ "Url" ] && n = "t") || (mods = [ "Req" ] && n = "json-out") in
  let mem set n = List.mem n set in
  let any leaf set = ty_exists ~leaf ~via:(mem set) in
  let under leaf a u = ty_under ~under:false ~leaf ~via_any:(mem a) ~via_under:(mem u) in
  let min_any, min_under = leaf_types ~leaf:is_minted items in
  let rec strip (t : Ast.ty) = match t with TRefine (_, b, _) | TSendable b -> strip b | t -> t in
  let rec spine t = match strip t with TArrow (ps, r) -> let qs, f = spine r in (List.map snd ps @ qs, f) | t -> ([], t) in
  let defs = List.filter_map (function NType { name; def = Some d; _ } -> Some (name, d) | _ -> None) items in
  let opaques = List.filter_map (function NType { name; def = None; _ } -> Some name | _ -> None) items in
  (* type variables. A "type variable" is a [TVar] naming no type of the file (the parser makes every
     lowercase name a [TVar]). Only the file's OPAQUE types are exempt wrappers; aliases, records and
     variants are looked through to their arguments. *)
  let file_types = List.filter_map (function NType { name; _ } -> Some name | _ -> None) items in
  let rec vars ~exempt (t : Ast.ty) =
    match t with
    | TVar n -> if List.mem n file_types then [] else [ n ]
    | TName ([], n, _) when exempt && List.mem n opaques -> []
    | t -> List.concat_map (vars ~exempt) (children t)
  in
  let all_vars t = vars ~exempt:false t in
  (* the variables a stub can OBTAIN from a parameter [t]: those outside arrows and,
     inside a parameter arrow, those in a positive position (polarity flips under each arrow parameter:
     the arrow's result, the parameter of its parameter, ...); a variable the stub can only give to a
     parameter arrow (its parameter) is not obtained *)
  let rec obtained ~pos (t : Ast.ty) =
    match t with
    | TVar n -> if pos && not (List.mem n file_types) then [ n ] else []
    | TArrow (ps, r) -> List.concat_map (fun (_, p) -> obtained ~pos:(not pos) p) ps @ obtained ~pos r
    | t -> List.concat_map (obtained ~pos) (children t)
  in
  let def_tys : Ast.tydef -> Ast.ty list = function
    | Variant (cs, _) -> List.concat_map snd cs
    | Record fs -> List.map (fun (f : Ast.field) -> f.fty) fs
    | Alias t -> [ t ]
    | Gadt gs -> List.concat_map (fun (g : Ast.gctor) -> List.map snd g.gargs) gs
  in
  (* every arrow subterm of a written type (and of the same-file types it reaches), the type first *)
  let rec subst env (t : Ast.ty) : Ast.ty =
    match t with TVar n -> (match List.assoc_opt n env with Some u -> u | None -> t) | t -> map_children (subst env) t
  in
  let tparams = List.filter_map (function NType { name; params; def = Some _; _ } -> Some (name, params) | _ -> None) items in
  (* the definition bodies of the file's transparent types applied in [t], arguments substituted, to a
     fixed point; each (type, arguments) instance is expanded once per call (shared definitions), and a
     definition already being expanded on the current path whose arguments grew is expanded once more
     and no further (at most one grown expansion per path: a polymorphically recursive one is inspected
     one level past the first growth; a swap or permutation of them has finitely many instances, which
     the memo terminates) *)
  let insts (t : Ast.ty) =
    let seen = Hashtbl.create 16 in
    let rec size (t : Ast.ty) = 1 + sizes (children t) and sizes ts = List.fold_left (fun s t -> s + size t) 0 ts in
    let grown path n args = List.exists (fun (m, a) -> m = n && sizes args > sizes a) path in
    let rec walk ~grew path (t : Ast.ty) =
      let use n args =
        let g = grown path n args in
        if Hashtbl.mem seen (n, args) || (g && grew) || not (List.mem_assoc n defs) then []
        else begin
          Hashtbl.add seen (n, args) ();
          let ps = List.assoc n tparams in
          let env = if List.length ps = List.length args then List.combine ps args else [] in
          let bodies = List.map (subst env) (def_tys (List.assoc n defs)) in
          bodies @ List.concat_map (walk ~grew:(grew || g) ((n, args) :: path)) bodies
        end
      in
      match t with
      | TVar n -> use n []
      | TName ([], n, args) -> use n args @ List.concat_map (walk ~grew path) args
      | t -> List.concat_map (walk ~grew path) (children t)
    in
    walk ~grew:false [] t
  in
  let subterms ty = ty :: (arrows ty @ List.concat_map arrows (insts ty)) in
  let val_tys = List.filter_map (function NVal { ty; attrs; _ } when not (List.mem Lemma attrs) -> Some ty | _ -> None) items in
  let all_tys = val_tys @ List.concat_map (fun (_, d) -> def_tys d) defs in
  (* one taint kind: its leaf, its sinks, the file's opaque types it taints (to a fixpoint) *)
  let kind ~taint ~sink ~prel =
    let sink_any, sink_under = leaf_types ~leaf:sink items in
    let reach = any sink sink_any in
    let mut =
      let rec fix set =
        let w = writable ~reach ~mut:(mem set) ~defined:(fun n -> List.mem_assoc n defs) in
        let set' =
          List.filter_map
            (fun (n, d) ->
              let mutf = match d with Ast.Record fs -> List.exists (fun (f : Ast.field) -> f.fmutable && reach f.fty) fs | _ -> false in
              if mutf || List.exists w (def_tys d) then Some n else None)
            defs
        in
        if List.length set' = List.length set then set else fix set'
      in
      fix []
    in
    let writable = writable ~reach ~mut:(mem mut) ~defined:(fun n -> List.mem_assoc n defs) in
    let tainted_by opq =
      let leaf mods n = taint mods n || (mods = [] && mem opq n) in
      any leaf (fst (leaf_types ~leaf items))
    in
    let rec opq_fix opq =
      let tainted = tainted_by opq in
      let built o =
        let names_o = any (fun m n -> m = [] && n = o) (fst (leaf_types ~leaf:(fun m n -> m = [] && n = o) items)) in
        List.exists
          (fun ty -> List.exists (fun st -> let ps, r = spine st in (List.exists tainted ps || List.exists (fun p -> vars ~exempt:true p <> []) ps) && names_o r) (subterms ty))
          val_tys
        || List.exists (fun t -> List.exists (List.exists tainted) (apps o t)) all_tys
      in
      let opq' = List.filter (fun o -> mem opq o || built o) opaques in
      if List.length opq' = List.length opq then opq else opq_fix opq'
    in
    let opq = opq_fix [] in
    let direct = tainted_by [] and tainted = tainted_by opq in
    (* clause (a) on one spine: [Some via] when it launders, [via] the opaque route if not direct *)
    let spine_a t =
      let params, result = spine t in
      if List.exists tainted params && (reach result || List.exists (fun p -> under sink sink_any sink_under p || writable p) params)
      then Some (not (List.exists direct params))
      else None
    in
    (* clause (a) by polarity (11 §6): from the stub's side a val's parameters are
       received (Neg), its result given (Pos), each arrow parameter flips; Both (invariant, sticky) for
       every argument of a head other than list/option/result/iarray/Seq.t/tuple, every argument of the
       file's opaque types and every mutable field. Same-file types are entered at the polarity of each
       occurrence, arguments substituted (memo (name, args, pol); the grown-arguments rule of [insts]).
       A T (the [taint] leaf, or a file opaque in [opq]) counts at Neg or Both, an S ([sink] leaf) at Pos
       or Both, a mutable string-like at any polarity; a type variable is neither; another module's type
       is a leaf. [Some via] when the val launders, [via] when no T is direct. *)
    let pol_a (ty : Ast.ty) =
      let t_direct = ref false and t_via = ref false and s_out = ref false and t_name = ref None in
      let seen = Hashtbl.create 16 in
      let rec size (t : Ast.ty) = 1 + sizes (children t) and sizes ts = List.fold_left (fun s t -> s + size t) 0 ts in
      let grown path n args = List.exists (fun (m, a) -> m = n && sizes args > sizes a) path in
      let flip = function `Pos -> `Neg | `Neg -> `Pos | `Both -> `Both in
      let recv pol = pol <> `Pos and give pol = pol <> `Neg in
      let rec walk ~grew path pol (t : Ast.ty) =
        let go = walk ~grew path in
        let named n args =
          if mem opq n && recv pol then t_via := true;
          if List.mem_assoc n defs then begin
            let g = grown path n args in
            if not (Hashtbl.mem seen (n, args, pol) || (g && grew)) then begin
              Hashtbl.add seen (n, args, pol) ();
              let ps = List.assoc n tparams in
              let env = if List.length ps = List.length args then List.combine ps args else [] in
              (* an argument the body never reaches is walked at this polarity; on an
                 arity mismatch every argument is walked as Both *)
              (if List.length ps <> List.length args then List.iter (go `Both) args
               else
                 let used = List.concat_map ty_names (def_tys (List.assoc n defs)) in
                 List.iter2 (fun p a -> if not (List.mem p used) then go pol a) ps args);
              let path = (n, args) :: path and grew = grew || g in
              match List.assoc n defs with
              | Ast.Record fs ->
                  List.iter (fun (f : Ast.field) -> walk ~grew path (if f.fmutable then `Both else pol) (subst env f.fty)) fs
              | d -> List.iter (walk ~grew path pol) (List.map (subst env) (def_tys d))
            end
          end
          else List.iter (go `Both) args
        in
        match t with
        | TArrow (ps, r) -> List.iter (fun (_, p) -> go (flip pol) p) ps; go pol r
        | TVar n -> if List.mem n file_types then named n []
        | TName (mods, n, args) ->
            if (taint mods n || (mods <> [] && List.mem (String.concat "." (mods @ [ n ])) prel)) && recv pol then begin
              t_direct := true;
              (* the message names the tainted type the val reaches *)
              if !t_name = None then t_name := Some (String.concat "." (mods @ [ n ]))
            end;
            if mut_string_like mods n || (sink mods n && give pol) then s_out := true;
            if mods = [] && List.mem n file_types then named n args
            else if immutable_container mods n then List.iter (go pol) args
            else List.iter (go `Both) args
        | TTuple ts -> List.iter (go pol) ts
        | TRefine (_, b, _) | TSendable b -> go pol b
        | TResult (a, RowType e) -> go pol a; go pol e
        | TResult (a, Row r) -> go pol a; List.iter (fun (_, ts) -> List.iter (go pol) ts) r
      in
      walk ~grew:false [] `Pos ty;
      if (!t_direct || !t_via) && !s_out then Some (not !t_direct, !t_name) else None
    in
    (* clause (c): an application of a file opaque type to both T and a sink *)
    let witness ty = List.find_opt (fun o -> List.exists (fun args -> List.exists tainted args && List.exists reach args) (apps o ty)) opaques in
    (spine_a, pol_a, witness, opq, writable)
  in
  let sink_req = string_like and sink_secret mods n = string_like mods n || is_req mods n in
  let prel_req, prel_sec = Lazy.force !prelude_tainted in
  let _, pa_req, w_req, opq_req, writable_s = kind ~taint:is_req ~sink:sink_req ~prel:prel_req in
  let _, pa_sec, w_sec, opq_sec, _ = kind ~taint:is_secret ~sink:sink_secret ~prel:prel_sec in
  (* the provenance type actually written (the audit message names it, not always Req.text) *)
  let rec names_in (t : Ast.ty) =
    match t with
    | TVar _ -> []
    | TName (m, n, args) -> String.concat "." (m @ [ n ]) :: List.concat_map names_in args
    | t -> List.concat_map names_in (children t)
  in
  let found ~direct cands w =
    let pick tys = List.find_opt (fun n -> List.mem n cands) (List.concat_map names_in tys) in
    match pick direct with Some n -> n | None -> ( match pick val_tys with Some n -> n | None -> w)
  in
  let spine_msg ~top name t =
    let params, result = spine t in
    let launder w opq via =
      let w = if w = "Req.text" then found ~direct:params [ "Req.text"; "Req.json"; "Req.json-view"; "Req.json-out" ] w else w in
      let through = if via then Printf.sprintf " through the file's opaque %s" (String.concat ", " (List.map (Printf.sprintf "`%s`") opq)) else "" in
      Some (Printf.sprintf "`%s` turns `%s` into `string`%s; add `(audit \"...\")` or keep the result `%s`" name w through w)
    in
    if any is_minted min_any result || List.exists (under is_minted min_any min_under) params then
      Some (Printf.sprintf "`%s` mints `Html.t`/`Url.t`/`Req.json-out`; add `(audit \"...\")`" name)
    else if t != top then None
    else
      (* clause (a) once per val, by the polarity walk; the mint check above stays per subterm *)
      let named d = function Some n when n <> d -> n | _ -> d in
      match pa_req t with
      | Some (via, nm) -> launder (named "Req.text" nm) opq_req via
      | None -> ( match pa_sec t with Some (via, nm) -> launder (named "Secret.t" nm) opq_sec via | None -> None)
  in
  (* clauses (d) and (e): [Some msg] when the written type launders through a type variable *)
  let sset = fst (leaf_types ~leaf:string_like items) in
  let rec find_s (t : Ast.ty) =
    let first = List.find_map find_s in
    match t with
    | TVar n -> if List.mem n sset then Some n else None
    | TName (mods, n, args) ->
        if string_like mods n then Some (String.concat "." (mods @ [ n ])) else if mods = [] && List.mem n sset then Some n else first args
    | t -> first (children t)
  in
  (* a [(catch string)] val's outermost result has its error position exempt; nested ones count *)
  let result_sink ~skip_err result =
    match (skip_err, strip result) with
    | true, TResult (a, _) -> find_s a
    | _ -> find_s result
  in
  (* [(e)] on one spine: the variable and the sink (None: a writable parameter) *)
  let e_check ~skip_err params result =
    let sink = result_sink ~skip_err result in
    if sink = None && not (List.exists writable_s params) then None
    else
      (* a parameter arrow that is a printer (string-like result, or writable parameter) covers its variables *)
      let printed =
        List.concat_map
          (fun p ->
            List.concat_map
              (fun st -> let ps, r = spine st in if find_s r <> None || List.exists writable_s ps then List.concat_map all_vars ps else [])
              (arrows p))
          params
      in
      match List.filter (fun v -> not (List.mem v printed)) (List.concat_map (obtained ~pos:true) params) with
      | v :: _ -> Some (v, sink)
      | [] -> None
  in
  let e_msg name (v, sink) =
    let into = match sink with Some s -> Printf.sprintf "into `%s`" s | None -> "into a writable parameter" in
    let what = if sink = None then "a writable string-like parameter" else "a string-like result" in
    Printf.sprintf "`%s` can turn any type %s; add `(audit \"...\")` (clause e: type variable `%s` in a parameter with %s)" name into v what
  in
  let d_check ?(bound = []) params result =
    let in_params = bound @ List.concat_map all_vars params in
    List.find_opt (fun v -> not (List.mem v in_params)) (vars ~exempt:true result)
  in
  let d_msg name v =
    Printf.sprintf "`%s` can produce any type from nothing; add `(audit \"...\")` (clause d: a result type variable `%s` occurs in no parameter)" name v
  in
  (* the outermost arrows of a type (not nested in another arrow) *)
  let rec top_arrows (t : Ast.ty) =
    match t with TArrow _ -> [ t ] | t -> List.concat_map top_arrows (children t)
  in
  (* the arrows a stub SUPPLIES, starting at polarity [pos] (true: a parameter the user
     supplies): an arrow in a negative position (a parameter of a user-supplied arrow, an arrow in the
     result, recursively with the polarity flipping under each arrow parameter), each as its whole
     curried spine; (e) checks each as a function the stub returns *)
  let rec supplied ~pos (t : Ast.ty) =
    match t with
    | TArrow _ ->
        let qs, f = spine t in
        (if pos then [] else [ t ]) @ List.concat_map (supplied ~pos:(not pos)) qs @ supplied ~pos f
    | t -> List.concat_map (supplied ~pos) (children t)
  in
  let clauses name attrs ty =
    (* a typed row's error position is exempt as (catch string)'s is *)
    let skip_err = match catch_kind_of attrs with Some (`Str | `Row _) -> true | Some `Opt | None -> false in
    let params, result = spine ty in
    match d_check params result with
    | Some v -> Some (d_msg name v)
    | None -> (
        let stub_made =
          List.find_map
            (fun st -> let ps, r = spine st in Option.map (e_msg name) (e_check ~skip_err:false ps r))
            (List.concat_map (supplied ~pos:true) params @ supplied ~pos:false result)
        in
        match e_check ~skip_err params result with
        | Some r -> Some (e_msg name r)
        | None when stub_made <> None -> stub_made
        | None ->
            (* the file's transparent types it reaches, each instantiated with the use's arguments: an
               arrow held in one is checked as in (d) (outermost arrows; a variable of the val's own parameters
               counts as bound) and (e) (at any depth) *)
            let bound = List.concat_map all_vars params in
            let dts = insts ty in
            match
              List.find_map
                (fun dt -> List.find_map (fun st -> let ps, r = spine st in Option.map (d_msg name) (d_check ~bound ps r)) (top_arrows dt))
                dts
            with
            | Some m -> Some m
            | None ->
                List.find_map
                  (fun dt ->
                    List.find_map (fun st -> let ps, r = spine st in Option.map (e_msg name) (e_check ~skip_err:false ps r)) (arrows dt))
                  dts)
  in
  (* clause (f): a val whose result holds a [Sql.query] (at any depth, or through a type of the file) and
     whose parameters hold a string-like type, request text or a type variable it can obtain (as in (e)) builds a
     query from a text the compiler never read: [sql/non-literal] would not see it. A [Regex.t] in
     the result is the same trust (a shim to [Nl_rt_regex.of_text] would bypass [regex/non-literal]).
     An [Https.origin] or [Https.request] in the result is the same trust again (a sibling .ml calling
     [Nl_rt_https.origin_opt] on its own text would bypass [https/non-literal-origin]); a parameter that is already an
     Https value (an origin, a request) is no text source, so [(-> Https.origin Https.origin)] needs no audit *)
  let is_query mods n = (mods = [ "Sql" ] || mods = [ "Mssql" ]) && n = "query" in
  let is_regex mods n = mods = [ "Regex" ] && n = "t" in
  let q_any = fst (leaf_types ~leaf:is_query items) and req_any = fst (leaf_types ~leaf:is_req items) in
  let rx_any = fst (leaf_types ~leaf:is_regex items) in
  let is_https mods n = mods = [ "Https" ] && (n = "origin" || n = "request") in
  let hs_any = fst (leaf_types ~leaf:is_https items) in
  let is_origin mods n = mods = [ "Https" ] && n = "origin" in
  let or_any = fst (leaf_types ~leaf:is_origin items) in
  (* a file opaque type may be a string under its shim or in the sibling .ml (h-of, then mk),
     so for a Regex.t result it counts as a text source too *)
  let is_opq mods n = mods = [] && List.mem n opaques in
  let opq_any = fst (leaf_types ~leaf:is_opq items) in
  (* a val whose result holds an [Https.client] hands nl a client built outside the prelude constructors (a
     sibling .ml can call the OCaml-only seams with its own dialler and anchors), whatever its parameters *)
  (* an [Https.trust] too, since a sibling .ml can decode any anchors (Nl_rt_https.trust_env_at) and
     Https.client then trusts them *)
  let is_client mods n = mods = [ "Https" ] && (n = "client" || n = "trust") in
  let cl_any = fst (leaf_types ~leaf:is_client items) in
  (* for an Https origin or request result, an Eio capability parameter is a text source too (it can
     read configuration: an environment, a file, a socket); a zero-text parameter (an int) still is not *)
  let is_cap mods n =
    (mods = [ "Eio" ] && List.mem n [ "env"; "net"; "clock"; "mono"; "source"; "sink"; "flow"; "socket"; "buf-read"; "path"; "mgr" ])
    || (mods = [ "Eio"; "Disk" ] && n = "t")
  in
  let cap_any = fst (leaf_types ~leaf:is_cap items) in
  let rec cap_name (t : Ast.ty) =
    match t with
    | TName (mods, n, _) when is_cap mods n -> Some (String.concat "." (mods @ [ n ]))
    | TName ([], n, _) when List.mem n cap_any -> Some n
    | t -> List.find_map cap_name (children t)
  in
  let f_msg name ty =
    let params, result = spine ty in
    if any is_client cl_any result then
      Some (Printf.sprintf "`%s` returns an `Https.client` or `Https.trust` built outside the prelude Https; add `(audit \"...\")`" name)
    else
    let built =
      if any is_query q_any result then Some ("Sql.query", "sql/non-literal")
      else if any is_regex rx_any result then Some ("Regex.t", "regex/non-literal")
      else if any is_https hs_any result then
        Some ((if any is_origin or_any result then "Https.origin" else "Https.request"), "https/non-literal-origin")
      else None
    in
    match built with
    | None -> None
    | Some (what, code) ->
        let source p =
          match find_s p with
          | Some s -> Some s
          | None -> (
              if any is_req req_any p then Some "Req.text"
              else
                match List.nth_opt (obtained ~pos:true p) 0 with
                | Some v -> Some v
                | None when code <> "sql/non-literal" && any is_opq opq_any p ->
                    Some (Option.value ~default:"an opaque type" (List.find_opt (fun n -> List.mem n opaques || List.mem n opq_any) (ty_names p)))
                | None when code = "https/non-literal-origin" && any is_cap cap_any p ->
                    Some (Option.value ~default:"an Eio capability" (cap_name p))
                | None -> None)
        in
        Option.map
          (fun s ->
            Printf.sprintf "`%s` builds a `%s` from `%s`, a text the compiler never read (%s); add `(audit \"...\")`" name what s code)
          (List.find_map source params)
  in
  function
  | NType _ -> None
  | NVal { attrs; _ } when List.mem Lemma attrs -> None
  | NVal { name; ty; attrs; _ } -> (
      let ty = norm ty in
      match List.find_map (spine_msg ~top:ty name) (subterms ty) with
      | Some msg -> Some msg
      | None -> (
          match (match clauses name attrs ty with Some m -> Some m | None -> f_msg name ty) with
          | Some msg -> Some msg
          | None -> (
          let all = ty :: insts ty in
          let wit w = List.find_map w all in
          match (wit w_req, wit w_sec) with
          | Some o, _ | None, Some o ->
              Some (Printf.sprintf "`%s` holds the file's opaque `%s` applied to a tainted type and `string`, which can convert one to the other; add `(audit \"...\")`" name o)
          | None, None -> None)))

let provenance_check items =
  let shape = provenance_shape items in
  let fix = { Diag.title = "add (audit \"reason\") to the item"; applicability = Hint; kind = None; cls = Local; edits = [] } in
  function
  | NType _ -> None
  | NVal { attrs; _ } when List.exists (function Audit r -> r <> "" | _ -> false) attrs -> None
  | NVal { span; path; _ } as it -> (
      match shape it with
      | Some msg -> Some (Diag.make ~code:"nli/provenance-audit" ~span ~path ~expected:"(audit \"reason\")" ~fixes:[ fix ] msg)
      | None -> None)

(* a val whose shape needs the audit carries the never-written [Provenance]
   attribute, which [Trust.provenance_sites] counts whether or not the item is also [sendable] *)
let mark_provenance items =
  let shape = provenance_shape items in
  List.map
    (function
      | NVal ({ attrs; _ } as v) as it when shape it <> None -> NVal { v with attrs = attrs @ [ Provenance ] }
      | it -> it)
    items

let diags_of_run (r, ds) = match r with Ok v -> if ds = [] then Ok v else Error ds | Error d -> Error (ds @ [ d ])

let item (s : Sexp.t) : (item, Diag.t list) result =
  let one r = Result.map_error (fun d -> [ d ]) r in
  match s.node with
  | List (Paren, { node = Atom (Ident, "val"); _ } :: { node = Atom (Ident, name); _ } :: c :: t :: rest)
    when Core_parse.is_ident ":" c -> (
      match Core_parse.val_ty t with
      | Error ds -> Error ds
      | Ok ty ->
          let* attrs = one (attrs_of ~whole:s ~allowed:(fun a -> a <> Private && a <> Once) rest) in
          (* affine names are type variables of the type, borrow names its parameters *)
          let* () =
            let forms = List.filter (fun (a : Sexp.t) -> match Core_parse.head_of a with Some ("affine" | "borrow") -> true | _ -> false) rest in
            let abs = List.filter_map (function Affine ns -> Some (Ast.Affine ns) | Borrow ns -> Some (Ast.Borrow ns) | _ -> None) attrs in
            match Core_parse.run (fun () -> Core_parse.check_affine_borrow ~params:(Core_parse.arrow_param_names ty) ~types:[ ty ] forms abs) with
            | Ok (), [] -> Ok ()
            | Error d, _ | Ok (), d :: _ -> Error [ d ]
          in
          Ok (NVal { name; ty; attrs; span = s.span; path = s.path }))
  | List (Paren, { node = Atom (Ident, "val"); _ } :: _) -> Error [ bad s "(val name : type attr*)" "malformed `val` item" ]
  | List (Paren, { node = Atom (Ident, "lemma"); _ } :: { node = Atom (Ident, name); _ } :: ps :: attrs) ->
      (* 06 §5: a bodiless lemma, an assumption the trust report counts; its type is the dependent
         arrow of {!Core_parse.lemma_arrow} *)
      let* ty =
        diags_of_run
          (Core_parse.run (fun () -> Core_parse.lemma_arrow s (Core_parse.lemma_params "lemma" Core_parse.lemma_sig_shape ps) attrs))
      in
      Ok (NVal { name; ty; attrs = [ Lemma ]; span = s.span; path = s.path })
  | List (Paren, { node = Atom (Ident, "lemma"); _ } :: _) -> Error [ bad s Core_parse.lemma_sig_shape "malformed `lemma` item" ]
  | List (Paren, { node = Atom (Ident, "type"); _ } :: h :: d :: rest) -> (
      let head =
        match h.node with
        | Atom (Ident, n) -> Some (n, [])
        | List (Paren, { node = Atom (Ident, n); _ } :: (_ :: _ as ps)) ->
            let names = List.filter_map Sexp.ident_name ps in
            if List.length names = List.length ps then Some (n, names) else None
        | _ -> None
      in
      (* a transparent item may put [once] before its definition, as an nl
         type does; [(type t opaque once)] puts it after [opaque], in the attribute order *)
      let pre_once, d, rest = match rest with d' :: r when Core_parse.is_ident "once" d -> (true, d', r) | _ -> (false, d, rest) in
      match head with
      | None -> Error [ bad h "name or (name tyvar+)" "malformed type head" ]
      | Some (name, params) when List.mem "once" (name :: params) ->
          Error
            [ Diag.make ~code:"parse/reserved" ~span:h.span ~path:h.path ~expected:"name or (name tyvar+)"
                "`once` is reserved in a type head: it marks an affine type, (type t opaque once)" ]
      | Some _ when pre_once && Core_parse.is_ident "opaque" d ->
          Error [ bad d "(type tyhead opaque once)" "write `once` after `opaque`: (type t opaque once)" ]
      | Some (name, params) ->
          let* def =
            match d.node with
            | Atom (Ident, "opaque") -> Ok None
            | List (Paren, { node = Atom (Ident, "gadt"); _ } :: _) ->
                Error [ bad d "(type tyhead opaque attr*)" "gadt definitions are not supported in .nli files in v0; declare the type opaque" ]
            | _ -> Result.map Option.some (diags_of_run (Core_parse.run (fun () -> Core_parse.tydef d)))
          in
          (* the tydef parser is shared; an inline record is refused here (v0) *)
          let* () =
            match (def, d.node) with
            | Some (Ast.Variant (_, (c, _) :: _)), List (Paren, _ :: cs) ->
                let at =
                  Option.value ~default:d
                    (List.find_opt (fun (x : Sexp.t) -> match x.node with List (Paren, h :: _) -> Sexp.ident_name h = Some c | _ -> false) cs)
                in
                Error [ bad at "(Ctor type*)" "an inline record constructor is not allowed in a `.nli` type item" ]
            | _ -> Ok ()
          in
          let allowed = function Private | Once | Shim _ | Phantom _ | Sendable | Audit _ | Target _ -> true | _ -> false in
          let* attrs = one (attrs_of ~type_item:true ~whole:s ~allowed rest) in
          let* attrs =
            if not pre_once then Ok attrs
            else if List.mem Once attrs then Error [ bad s "(type tyhead once tydef attr*)" "`once` is written twice" ]
            else Ok (List.filter (fun a -> a = Private) attrs @ (Once :: List.filter (fun a -> a <> Private) attrs))
          in
          let* () =
            match List.find_map (function Phantom ns -> Some ns | _ -> None) attrs with
            | None -> Ok ()
            | Some ns ->
                let at = Option.value ~default:s (List.find_opt (fun (a : Sexp.t) -> Core_parse.head_of a = Some "phantom") rest) in
                if not (List.exists (function Shim _ -> true | _ -> false) attrs) then
                  Error [ bad at "(type tyhead opaque (shim \"Path\") (phantom tyvar+))" "`phantom` needs a `(shim ..)`: it names parameters the shim type lacks" ]
                else (match List.find_opt (fun n -> not (List.mem n params)) ns with
                  | Some n -> Error [ bad at "(phantom tyvar+) naming parameters of the type head" (Printf.sprintf "`%s` is not a parameter of `%s`" (clip 40 n) (clip 40 name)) ]
                  | None -> Ok ())
          in
          let* () =
            match (def, rest) with
            | (None | Some (Ast.Alias _ | Gadt _)), (p : Sexp.t) :: _ when List.mem Private attrs ->
                Error [ bad p Core_parse.private_shape Core_parse.private_msg ]
            | _ -> Ok ()
          in
          Ok (NType { name; params; def; attrs; span = s.span; path = s.path }))
  | List (Paren, { node = Atom (Ident, "type"); _ } :: _) ->
      Error [ bad s "(type tyhead opaque attr*) or (type tyhead tydef attr*)" "malformed `type` item" ]
  | _ -> Error [ bad s "(val ...), (type ...) or (sql-policy ...)" "a .nli file holds only val, type and sql-policy items" ]

(* A user .nli val's (affine ..)/(borrow ..) asserts something about OCaml code, so it
   carries a non-empty (audit "reason") (the prelude is exempt, as for sendable); the file's own
   once types never sit in a container or a non-once type (once/in-container, 03 §4.8). *)
let once_checks ~prelude items =
  let once_names = List.filter_map (function NType { name; attrs; _ } when List.mem Once attrs -> Some name | _ -> None) items in
  let audit =
    if prelude then []
    else
      List.filter_map
        (function
          | NVal { name; attrs; span; path; _ }
            when List.exists (function Affine _ | Borrow _ -> true | _ -> false) attrs
                 && not (List.exists (function Audit r -> r <> "" | _ -> false) attrs) ->
              Some
                (Diag.make ~code:"parse/bad-form" ~span ~path ~expected:attr_shape
                   ~fixes:[ { Diag.title = "add (audit \"reason\") after the attributes"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                   (Printf.sprintf "`%s`: (affine ..) and (borrow ..) on a .nli val need a non-empty (audit \"reason\")" (clip 60 name)))
          | _ -> None)
        items
  in
  (* the file's transparent aliases expand first: once-ness is decided on what an
     alias names *)
  let aliases = List.filter_map (function NType { name; params; def = Some (Ast.Alias b); _ } -> Some (name, (params, b)) | _ -> None) items in
  let rec expand seen (t : Ast.ty) : Ast.ty =
    let named key args =
      match List.assoc_opt key aliases with
      | Some (ps, body) when (not (List.mem key seen)) && List.length ps = List.length args ->
          let sub = List.combine ps (List.map (expand seen) args) in
          let rec subst (t : Ast.ty) = match t with TVar v when List.mem_assoc v sub -> List.assoc v sub | t -> map_children subst t in
          Some (expand (key :: seen) (subst body))
      | _ -> None
    in
    match t with
    | TVar n -> Option.value (named n []) ~default:t
    | TName (mods, n, args) -> ( match named (String.concat "." (mods @ [ n ])) args with Some e -> e | None -> map_children (expand seen) t)
    | t -> map_children (expand seen) t
  in
  let expand = expand [] in
  let once_aliases = List.filter_map (function NType { name; def = Some (Ast.Alias b); attrs; span; path; _ } when List.mem Once attrs -> Some (name, b, span, path) | _ -> None) items in
  let once_names = List.filter (fun n -> not (List.mem_assoc n aliases)) once_names in
  let is_once mods n = List.mem (String.concat "." (mods @ [ n ])) once_names in
  let containers =
    if once_names = [] && once_aliases = [] then []
    else
      List.concat_map
        (function
          | NVal { ty; span; path; _ } -> Option.to_list (Option.map (in_container_diag ~span ~path) (in_container ~is_once (expand ty)))
          | NType { name; def = Some (Ast.Alias b); attrs; span; path; _ } -> (
              let e = expand b in
              match in_container ~is_once e with
              | Some x -> [ in_container_diag ~span ~path x ]
              | None -> if List.mem Once attrs && not (written_once ~is_once e) then [ alias_once_diag ~span ~path name (Ast.ty_text b) ] else [])
          | NType { name; def = Some d; attrs; span; path; _ } ->
              let once = List.mem Once attrs in
              let tys : (string option * Ast.ty) list =
                match d with
                | Variant (cs, _) -> List.concat_map (fun (_, ts) -> List.map (fun t -> (None, t)) ts) cs
                | Record fs -> List.map (fun (f : Ast.field) -> ((if f.fmutable then Some f.fname.name else None), f.fty)) fs
                | Alias t -> [ (None, t) ]
                | Gadt gs -> List.concat_map (fun (g : Ast.gctor) -> List.map (fun (_, t) -> (None, t)) g.gargs) gs
              in
              List.filter_map
                (fun (mut, t) ->
                  let t = expand t in
                  match in_container ~is_once t with
                  | Some x -> Some (in_container_diag ~span ~path x)
                  | None when written_once ~is_once t -> (
                      match mut with
                      | Some f -> Some (mutable_once_diag ~span ~path f (Ast.ty_text t))
                      | None when not once -> Some (holds_once_diag ~span ~path name (Ast.ty_text t))
                      | None -> None)
                  | None -> None)
                tys
          | NType _ -> [])
        items
  in
  audit @ containers

(* the prelude types whose OCaml value holds an nl closure, by qualified name: those
   the {!fn_types} walk finds over the prelude .nli items (an arrow alias such as [Web.handler], an
   opaque type whose shim text holds [->]), through each other, plus the opaque holders whose shim
   text does not show it (forcing, awaiting, routing, rendering or weighing runs nl code; a query or a
   route parameter carries its codec closures; the browser env holds the listeners). The list is kept by
   hand: a new prelude opaque type whose runtime value holds a closure must be added here (the test
   "the prelude opaque types are classified" fails until it is classified) *)
let prelude_closure_holders =
  [ "Lazy.t"; "Par.promise"; "Route.t"; "Route.arm"; "Route.params"; "Route.param"; "Ui.program"; "Ui.node"; "Ui.attr"; "Ui.sub"; "Ui.fx";
    "Ui.Test.t"; "Ui.env"; "Eio.Flight.t"; "Bounded.Cache.t"; "Sql.query"; "Mssql.query";
    (* the client holds the dialler, the deadline and an X509.Authenticator.t, all functions *)
    "Https.client" ]

let prelude_modules = List.filter_map (fun (m, _) -> if m = "" then None else Some m) prelude_files

let prelude_fn_types =
  lazy
    (let files =
       List.map
         (fun (m, src) ->
           let r = Reader.read_string ~file:(String.uncapitalize_ascii m ^ ".nli") src in
           (m, List.filter_map (fun (t : Sexp.top) -> Result.to_option (item t.form)) r.tops))
         prelude_files
     in
     let rec fix set =
       let outside mods n = mods <> [] && List.mem (String.concat "." (mods @ [ n ])) set in
       let found = List.concat_map (fun (m, items) -> List.map (fun n -> if m = "" then n else m ^ "." ^ n) (fn_types ~outside items)) files in
       let set' = List.sort_uniq String.compare (prelude_closure_holders @ found) in
       if set' = set then set else fix set'
     in
     fix (List.sort_uniq String.compare prelude_closure_holders))

(* [fn_type mods n] for a user .nli's written types: the file's own type by {!fn_types}; a type named
   through a prelude module when the prelude's holds a closure; a type named through any other module
   always (conservative: its definition is not seen; write the parameter's type in this .nli) *)
let fn_type_of ?(prelude = false) items =
  let outside mods n =
    match mods with
    | [] -> false
    | h :: _ when prelude || List.mem h prelude_modules -> List.mem (String.concat "." (mods @ [ n ])) (Lazy.force prelude_fn_types)
    | _ -> true
  in
  let declared = declared_type_names items and ns = fn_types ~outside items in
  fun mods n ->
    let k = String.concat "." (mods @ [ n ]) in
    if List.mem k declared then List.mem k ns else outside mods n

(* an opaque type of the file whose shim text names [exn] or [Printexc.t] (a word) *)
let exn_opaque items =
  let re = Str.regexp "\\(^\\|[^A-Za-z0-9_']\\)\\(exn\\|Printexc\\.t\\)\\($\\|[^A-Za-z0-9_']\\)" in
  let mentions p = try ignore (Str.search_forward re p 0); true with Not_found -> false in
  fun n -> List.exists (function NType { name; def = None; attrs; _ } -> name = n && List.exists (function Shim p -> mentions p | _ -> false) attrs | _ -> false) items

let example_only_msg = "examples are prelude-only"

(* [(example EXPR)]: its text as written in [src], or the shape diagnostic *)
let example_of ~src (s : Sexp.t) =
  match s.node with
  | List (Paren, [ _; e ]) when Core_parse.always_true e -> Error (Diag.make ~code:"parse/bad-form" ~span:e.span ~path:e.path ~expected:"(example expr)" Core_parse.always_true_msg)
  | List (Paren, [ _; _ ]) -> Ok (String.sub src s.span.start.off (s.span.stop.off - s.span.start.off))
  | _ -> Error (bad s "(example expr)" "malformed `example`: expected (example expr)")

let is_example (s : Sexp.t) = Core_parse.head_of s = Some "example"

(* the checks over a file's items, once all are read *)
let parse_items ~prelude (r : Reader.result) items ds =
  let fn_type = fn_type_of ~prelude items and exn_opaque = exn_opaque items in
  let opaque n = List.exists (function NType { name; def = None; _ } -> name = n | NType _ | NVal _ -> false) items in
  (* the (catch) and (paid) diagnostics, found after every item is read, in source order with the rest *)
  let once_ds = once_checks ~prelude items in
  let local_quota = declares_quota items in
  match Diag.sort (r.diags @ ds @ List.filter_map (catch_check ~fn_type ~opaque ~exn_opaque) items @ List.filter_map (paid_check ~local_quota) items @ once_ds @ if prelude then [] else List.filter_map (provenance_check items) items) with
  | [] -> Ok (if prelude then items else mark_provenance items)
  | ds -> Error ds

(* {!parse}, and the prelude's examples beside the items ([item] reads items only). In a user .nli an example
   is refused: the importer names the module, so its qualified text has no fixed meaning there. *)
let parse_with_examples ?(prelude = false) ~file src : (item list * example list, Diag.t list) result =
  let r = Reader.read_string ~file src in
  let items, exs, ds, _ =
    List.fold_left
      (fun (is, exs, ds, anchor) (t : Sexp.top) ->
        if is_example t.form then
          if not prelude then
            (is, exs, ds @ [ Diag.make ~code:"parse/bad-form" ~span:t.form.span ~path:t.form.path ~expected:"no (example ..) in a user .nli"
                               ~fixes:[ { Diag.title = "state it as a (test ..) in the .nl file that imports this one"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                               example_only_msg ], anchor)
          else
            match example_of ~src t.form with
            | Error d -> (is, exs, ds @ [ d ], anchor)
            | Ok etext -> (is, ({ etext; eanchor = anchor; emelange = false; espan = t.form.span }, t.form) :: exs, ds, anchor)
        else if Sql_policy_item.is_policy t.form then
          (* read and shape-checked here, kept apart from the items ({!policies}) *)
          match Sql_policy_item.parse t.form with Ok _ -> (is, exs, ds, anchor) | Error d -> (is, exs, ds @ [ d ], anchor)
        else
          match item t.form with
          | Ok i ->
              (* a bodiless lemma is not a binding: the anchor stays the previous val or type *)
              let anchor = match i with NVal { attrs; _ } when List.mem Lemma attrs -> anchor | NVal { name; _ } | NType { name; _ } -> Some name in
              (i :: is, exs, ds, anchor)
          | Error d -> (is, exs, ds @ d, anchor))
      ([], [], [], None) r.tops
  in
  let ds = ds @ Sql_policy_item.duplicates (List.filter_map (fun (t : Sexp.top) -> if Sql_policy_item.is_policy t.form then Result.to_option (Sql_policy_item.parse t.form) else None) r.tops) in
  match parse_items ~prelude r (List.rev items) ds with
  | Ok items ->
      let m = String.capitalize_ascii (Filename.remove_extension (Filename.basename file)) in
      let melange_names =
        List.filter_map (function NVal { name; attrs; _ } | NType { name; attrs; _ } -> if List.mem (Target "melange") attrs then Some name else None) items
      in
      let names_melange (a : string) = List.exists (fun n -> a = m ^ "." ^ n || (m = "Stdlib" && a = n)) melange_names in
      let rec refers (x : Sexp.t) = match x.node with Atom (Ident, a) -> names_melange a | List (_, l) -> List.exists refers l | Atom _ -> false in
      Ok (items, List.rev_map (fun (x, form) -> { x with emelange = refers form }) exs)
  | Error ds -> Error ds

let parse ?(prelude = false) ~file src : (item list, Diag.t list) result = Result.map fst (parse_with_examples ~prelude ~file src)

(* An import's .nli path: relative to the importing .nl file's directory (the type checker, the
   sql-queries expander, nl scope and project mode's sibling sources resolve it through this one rule) *)
let import_path ~file rel = if Filename.is_relative rel && Filename.dirname file <> "." then Filename.concat (Filename.dirname file) rel else rel

(* the file's well-formed (sql-policy ..) items; {!parse} reports the malformed ones *)
let policies ~file src =
  let r = Reader.read_string ~file src in
  List.filter_map (fun (t : Sexp.top) -> if Sql_policy_item.is_policy t.form then (match Sql_policy_item.parse t.form with
        | Ok p ->
            (* the snapshot path is relative to the .nli file *)
            let schema = if Filename.is_relative p.schema && Filename.dirname file <> Filename.current_dir_name then Filename.concat (Filename.dirname file) p.schema else p.schema in
            (* a procedure contract's body path is relative to the .nli file too *)
            let rel f = if Filename.is_relative f && Filename.dirname file <> Filename.current_dir_name then Filename.concat (Filename.dirname file) f else f in
            let clauses = List.map (fun (c : Sql_policy_item.clause) -> match c.c with Procedure pr -> { c with c = Procedure { pr with body = Option.map rel pr.body } } | _ -> c) p.clauses in
            Some { p with schema; clauses }
        | Error _ -> None) else None) r.tops

let () =
  prelude_tainted :=
    lazy
      (let mods =
         List.filter_map
           (fun (m, src) -> if m = "" then None else match parse ~prelude:true ~file:(m ^ ".nli") src with Ok items -> Some (m, items) | Error _ -> None)
           prelude_files
       in
       let reach ~seed base =
         let rec fix found =
           (* inside module [m] a sibling is named unqualified, so an unqualified [n]
              is a leaf when [m.n] is listed or already found. The test is by name: a type variable written
              like a tainted sibling (an [a] beside a tainted [m.a]) would count as that sibling too; no prelude
              type has one *)
           let leaf m ms n =
             base ms n
             || (ms <> [] && List.mem (String.concat "." (ms @ [ n ])) found)
             || (ms = [] && List.mem (m ^ "." ^ n) found)
           in
           let found' =
             List.sort_uniq compare (found @ List.concat_map (fun (m, items) -> List.map (fun n -> m ^ "." ^ n) (fst (leaf_types ~leaf:(leaf m) items))) mods)
           in
           if List.length found' = List.length found then found else fix found'
         in
         fix (List.sort_uniq compare seed)
       in
       let listed_req, listed_sec = prelude_opaque_tainted in
       let is_listed l ms n = ms <> [] && List.mem (String.concat "." (ms @ [ n ])) l in
       ( reach ~seed:listed_req (fun ms n -> (ms = [ "Req" ] && List.mem n [ "text"; "json"; "json-view"; "json-out" ]) || is_listed listed_req ms n),
         reach ~seed:listed_sec (fun ms n -> (ms = [ "Secret" ] && n = "t") || is_listed listed_sec ms n) ))

(* across the program's user .nli files ([(items, module path as imported)], in import order, one
   file's items in order), every item with one OCaml path (its shim, else its module path and name)
   agrees on [(paid n)] with the first declaration of that path; each disagreeing item is refused. *)
let paid_conflicts (files : (item list * string list) list) : Diag.t list =
  let first = Hashtbl.create 16 in
  List.concat_map
    (fun (items, modpath) ->
      List.filter_map
        (function
          | NType _ -> None
          | NVal { name; attrs; span; path; _ } -> (
              let shim = match List.find_map (function Shim p -> Some p | _ -> None) attrs with Some p -> p | None -> String.concat "." (modpath @ [ name ]) in
              let key = canonical_ocaml_path shim and nl = String.concat "." (modpath @ [ name ]) and paid = paid_of attrs in
              match Hashtbl.find_opt first key with
              | None -> Hashtbl.replace first key (nl, paid); None
              | Some (_, p) when p = paid -> None
              | Some (other, p) ->
                  let text = function Some n -> Printf.sprintf "`(paid %d)`" n | None -> "without `(paid n)`" in
                  let mine = match paid with Some _ -> "with " ^ text paid | None -> text None in
                  Some
                    (Diag.make ~code:"nli/paid-conflict" ~span ~path ~expected:(match p with Some n -> Printf.sprintf "(paid %d)" n | None -> "no (paid n)")
                       ~fixes:[ { Diag.title = "declare the shim with the same (paid n) everywhere"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                       (Printf.sprintf "`%s` shims `%s` %s, which `%s` declares %s; every declaration of one shim agrees" (clip 40 nl) (clip 20 shim) mine
                          (clip 40 other) (text p)))))
        items)
    files

(* a path's last component in the emitter's value spelling (Mlname.value: `-` to `_`, first letter
   lower-cased), when it is not a module name; an unshimmed val's implied path carries the nl spelling *)
let value_spelled cs =
  let module_like m =
    m <> "" && m.[0] >= 'A' && m.[0] <= 'Z'
    && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) m
  in
  match List.rev cs with
  | last :: rest when not (module_like last) && Mlname.value last <> last -> Some (List.rev (Mlname.value last :: rest))
  | _ -> None

(* a shim's text with comments and blanks around dots dropped, and the paths inside it *)
let shim_paths (p : string) =
  (* OCaml allows comments and blanks around a path's dots ([Domain (* c *) . DLS . key]):
     drop the comments, then the blanks next to a dot *)
  let p =
    let p = Str.global_replace (Str.regexp "(\\*\\([^*]\\|\\*+[^*)]\\)*\\*+)") " " p in
    Str.global_replace (Str.regexp "[ \t]*\\.[ \t]*") "." p
  in
  (* a type shim is a type expression: each path in it, as well as the text as a whole *)
  let pathchar c = match c with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '\'' | '.' -> true | _ -> false in
  let paths =
    String.split_on_char ' ' (String.map (fun c -> if pathchar c then c else ' ') p) |> List.filter (fun s -> s <> "")
  in
  (p, paths)

(* an OCaml path ([(shim "..")] or implied) of a user .nli inside one of them, after
   canonicalisation; the prelude is not checked (it is the trusted base). [forbidden_components] is the
   first refused path's canonical components (the text as a whole, else the first path inside a type shim) *)
let forbidden_components (p : string) =
  let hit cs =
    match cs with
    | h :: _ :: _ when forbidden_shim_head h -> true
    | "Eio" :: m :: _ when List.mem m forbidden_eio -> true
    | h :: m :: _ when List.mem (h, m) forbidden_paths -> true
    (* Stdlib's unmarshalling value, the Marshal family's bare spelling (OCaml 5.2's In_channel has none) *)
    | [ v ] when List.mem v forbidden_shim_values -> true
    | _ -> false
  in
  let check s =
    let cs = canonical_components s in
    if hit cs then Some cs else match value_spelled cs with Some v when hit v -> Some v | _ -> None
  in
  let p, paths = shim_paths p in
  match check p with Some _ as r -> r | None -> List.find_map check paths

let forbidden_ocaml_path (p : string) = Option.is_some (forbidden_components p)

(* a module-relative path in a shim ([M.connect]) is emitted as written, so after [open P] OCaml
   reads it as [P.M.connect]. The import's reading is a conservative over-refusal, not an emission fact:
   without an open, [M.execute] names a top-level [M]; an import named by a forbidden head is read as if opened. The heads the check knows by name anchor a path
   (a forbidden head decides as written; the admitted typed runtime heads, Eio, Stdlib cannot sit under an opened
   module): every other dotted path inside [p] is also read under each of [prefixes] *)
let anchored_heads = forbidden_shim_heads @ List.map fst forbidden_paths @ [ "Eio"; "Stdlib" ]

let relative_readings ~prefixes (p : string) =
  let _, paths = shim_paths p in
  List.concat_map
    (fun s ->
      let raw = match String.split_on_char '.' s with h :: _ -> h | [] -> "" in
      match canonical_components s with
      | h :: _ :: _ as cs
        when h.[0] >= 'A' && h.[0] <= 'Z' && (not (List.mem h anchored_heads)) && raw <> "Stdlib"
             && not (String.starts_with ~prefix:"Stdlib__" raw) ->
          List.map (fun pre -> String.concat "." (pre @ cs)) prefixes
      | _ -> [])
    paths

(* a findlib library that exposes them *)
let forbidden_library = function "domainslib" | "threads" | "threads.posix" -> true | _ -> false

let forbidden_import ~span ~path what =
  (* the reason follows the refused path, not the head of a compound type shim's whole text *)
  let cs = match forbidden_components what with Some cs -> cs | None -> canonical_components what in
  let head = match cs with h :: _ -> h | [] -> "" in
  let pair l = match cs with h :: m :: _ -> List.mem (h, m) l | _ -> false in
  let par = ("use Par instead (Par.with_pool, parallel, Par.map, Par.spawn)", "use Par (07 §6)") in
  let fix, instead =
    if pair runtime_paths then par
    else if head = "Atomic" then ("use the prelude Atomic (Atomic.make, Atomic.get, Atomic.set, ..)", "use the prelude Atomic (07 §4.1)")
    else if List.mem head cast_heads || camlinternal head || List.mem head forbidden_shim_values then
      (* Obj is not a parallelism module; Par is no replacement. Marshal and
         input_value cast as Obj does *)
      ("declare the value's real type", Printf.sprintf "`%s` defeats the type system and the provenance types; declare the real type (11 §6)" head)
    else if List.mem head regex_shim_heads then
      ( "use Regex.of-text on a literal, or Regex.lit, seq, alt, anything and group",
        "a pattern is compiled from a literal when the file is checked: use Regex (regex/non-literal)" )
    else if
      List.mem head sql_shim_heads
      || pair sql_client_paths
    then
      ( "use Sql.read-query or Sql.write-query on a literal text (or Mssql.read-query, write-query)",
        "raw driver: query texts are checked from literals (Sql.read-query/write-query, Mssql twins)" )
    else if List.mem head tls_shim_heads || List.mem_assoc head forbidden_client_paths then
      ( "use the prelude Https (Https.origin on a literal, Https.install at startup, Https.client-of-net, Https.send)",
        "outbound HTTPS goes through Https, whose origins and header names are checked" )
    else if (head = "Nl_rt" || head = "Nl_rt_eio") && not (List.mem "Par" cs) then
      (* the runtime outside Par is not a parallelism escape; Par is no replacement *)
      ("use the prelude module that wraps it", "the runtime is reached only through the prelude modules that wrap it (11 §6)")
    else par
  in
  Diag.make ~code:"send/forbidden-import" ~span ~path
    ~fixes:[ { Diag.title = fix; applicability = Hint; kind = None; cls = Local; edits = [] } ]
    (Printf.sprintf "%s is not importable; %s" what instead)
