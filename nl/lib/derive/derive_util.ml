(* Shared machinery of the derivers (08 §3): the type-form parser, node builders, naming, and
   the one type walk every deriver uses (a type sexp to an expression, given what each type
   parameter stands for). Derivers build plain nl forms; the expander gives them spans, paths
   and an origin (Expand). *)

type tyinfo = {
  name : string;
  params : string list;
  def : Sexp.t;  (* the tydef as written *)
  derive_clause : Sexp.t;  (* this member's (derive ..), or the group's first one *)
  fields : field list;  (* record *)
  ctors : ctor list;  (* variant *)
  alias : Sexp.t option;  (* alias / structural type *)
  group : string list;  (* names of all types in the (and ..) group *)
}

and field = {
  fname : string;
  fty : Sexp.t;
  key : string;  (* (key "name"), default the field name *)
  default : Sexp.t option;
  opaque : bool;
  mutable_ : bool;
  fsx : Sexp.t;  (* the field form, for diagnostics *)
}

and ctor = { cname : string; cargs : Sexp.t list; ckey : string option; csx : Sexp.t }
(* [ckey]: the constructor form's trailing (key "wire"); [cargs] excludes it *)

(* 08 §3.2 order; Derive.all pairs these with the deriver variants *)
let deriver_names =
  [ "show"; "eq"; "compare"; "hash"; "yojson"; "sexp"; "gen"; "of-req-json"; "to-req-json"; "route-params"; "sql-params"; "sql-row"; "sql-conflict" ]

(* the Postgres derivers *)
let sql_derivers = [ "sql-params"; "sql-row"; "sql-conflict" ]

(* ---- node builders (dummy span and path; the expander stamps them) ---- *)

let mk node : Sexp.t = { node; span = Loc.dummy; path = []; mark = None; origin = None }
let atom s = mk (Atom (Ident, s))
let marked n s : Sexp.t = { (atom s) with mark = Some n }
let str s = mk (Atom (String, "\"" ^ String.escaped s ^ "\""))
let list l = mk (List (Paren, l))
let sq l = mk (List (Square, l))
let app f args = if args = [] then f else list (f :: args)
let form head args = list (atom head :: args)

(* Every node of [t] gets [span]. *)
let rec stamp span (t : Sexp.t) : Sexp.t =
  let node = match t.node with List (b, l) -> Sexp.List (b, List.map (stamp span) l) | a -> a in
  { t with node; span }

(* ---- naming (08 §3.2) ---- *)

let suffix_kinds =
  [ "to-yojson"; "of-yojson"; "to-sexp"; "of-sexp"; "of-req-json"; "to-req-json"; "route-params"; "route-param"; "to-sql"; "of-sql"; "sql-types" ]

(* fn_name "pp" "point" = "pp-point"; fn_name "to-yojson" "point" = "point-to-yojson".
   A qualified type keeps its module: fn_name "pp" "M.t" = "M.pp-t". *)
let fn_name kind ty =
  let qual, base =
    match String.rindex_opt ty '.' with
    | Some i -> (String.sub ty 0 (i + 1), String.sub ty (i + 1) (String.length ty - i - 1))
    | None -> ("", ty)
  in
  qual ^ if List.mem kind suffix_kinds then base ^ "-" ^ kind else kind ^ "-" ^ base

let param_fn ~prefix a = prefix ^ "-" ^ a

(* The type of values of [ti]: t or (t a b). *)
let self_ty ti = if ti.params = [] then atom ti.name else list (atom ti.name :: List.map atom ti.params)

(* ---- diagnostics ---- *)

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

let nearest name cands =
  let scored = List.filter_map (fun c -> let d = edit_distance name c in if d <= 2 && d < String.length name then Some (d, c) else None) cands in
  match List.sort compare scored with (_, c) :: _ -> Some c | [] -> None

let diag ?fixes code (at : Sexp.t) msg = Diag.make ~code ~span:at.span ~path:at.path ?fixes msg
let hint title : Diag.fix = { title; applicability = Hint; kind = None; cls = Local; edits = [] }

let clip n s = if String.length s <= n then s else String.sub s 0 (n - 3) ^ "..."

(* expand/derive-key-dup: the tags [tag_of c] of a variant's constructors not [skip]ped are distinct;
   [what] names the tag in the message; [ctors] (default the variant's) may be a record's fields
   recast, with [kind] "fields" *)
let key_dups ~what ~tag_of ?(skip = fun _ -> false) ?(kind = "constructors") ?(ctors : ctor list option) ti =
  let seen = ref [] in
  List.filter_map
    (fun c ->
      if skip c then None
      else
        let t = tag_of c in
        match List.assoc_opt t !seen with
        | Some other ->
            Some
              (diag "expand/derive-key-dup" c.csx
                 ~fixes:[ hint (Printf.sprintf "give `%s` a distinct (key \"..\")" (clip 40 c.cname)) ]
                 (clip 160
                    (Printf.sprintf "%s %s and %s of %s have the same %s \"%s\"" kind (clip 24 other) (clip 24 c.cname)
                       (clip 24 ti.name) what (clip 36 t))))
        | None -> seen := (t, c.cname) :: !seen; None)
    (Option.value ctors ~default:ti.ctors)

(* ---- the type form ---- *)

let head_name (s : Sexp.t) = match s.node with List (Paren, h :: _) -> Sexp.ident_name h | _ -> None
let is_derive s = head_name s = Some "derive"

(* Does [ty] mention a function type anywhere? *)
let rec has_arrow (ty : Sexp.t) =
  match ty.node with
  | List (Paren, h :: _) when Sexp.ident_name h = Some "->" -> true
  | List (_, l) -> List.exists has_arrow l
  | Atom _ -> false

exception Shape

let tyhead (h : Sexp.t) =
  let id (s : Sexp.t) = match Sexp.ident_name s with Some n -> n | None -> raise Shape in
  match h.node with
  | Atom (Ident, n) -> (n, [])
  | List (Paren, n :: (_ :: _ as ps)) -> (id n, List.map id ps)
  | _ -> raise Shape

let derivers_of (clause : Sexp.t) =
  match clause.node with List (Paren, _ :: names) -> names | _ -> []

let parse_field (f : Sexp.t) : field * Diag.t list =
  let build mutable_ x t attrs =
    let fname = match Sexp.ident_name x with Some n -> n | None -> raise Shape in
    let key = ref fname and default = ref None and opaque = ref false in
    let bad =
      List.filter_map
        (fun (a : Sexp.t) ->
          match a.node with
          | List (Paren, [ k; ({ node = Atom (String, raw); _ } as _s) ]) when Sexp.ident_name k = Some "key" -> (
              match Sexp.string_value raw with Some v -> key := v; None | None -> Some a)
          | List (Paren, [ k; e ]) when Sexp.ident_name k = Some "default" -> default := Some e; None
          | List (Paren, [ k ]) when Sexp.ident_name k = Some "opaque" -> opaque := true; None
          | List (Paren, k :: _) when Sexp.ident_name k = Some "lint-allow" -> None  (* checked by the expander *)
          | _ -> Some a)
        attrs
    in
    let ds =
      List.map
        (fun a ->
          diag "expand/derive-attr" a
            ~fixes:[ hint "remove it, or use (key \"name\"), (default expr) or (opaque)" ]
            (Printf.sprintf "unrecognised field attribute %s; derivers accept (key \"name\"), (default expr) and (opaque)"
               (Sexp.to_string a)))
        bad
    in
    ({ fname; fty = t; key = !key; default = !default; opaque = !opaque; mutable_; fsx = f }, ds)
  in
  match f.node with
  | List (Paren, m :: x :: c :: t :: rest) when Sexp.ident_name m = Some "mutable" && Sexp.ident_name c = Some ":" ->
      build true x t rest
  | List (Paren, x :: c :: t :: rest) when Sexp.ident_name c = Some ":" -> build false x t rest
  | _ -> raise Shape

let parse_ctor (c : Sexp.t) : ctor =
  match c.node with
  | Atom (Ident, n) -> { cname = n; cargs = []; ckey = None; csx = c }
  | List (Paren, n :: args) -> (
      let ckey, args =
        match List.rev args with
        | { node = List (Paren, [ k; { node = Atom (String, t); _ } ]); _ } :: before when Sexp.ident_name k = Some "key" -> (
            match Sexp.string_value t with Some s -> (Some s, List.rev before) | None -> raise Shape)
        | { node = List (Paren, k :: _); _ } :: _ when Sexp.ident_name k = Some "key" -> raise Shape
        | _ -> (None, args)
      in
      match Sexp.ident_name n with Some cname -> { cname; cargs = args; ckey; csx = c } | None -> raise Shape)
  | _ -> raise Shape

(* no deriver handles an inline record constructor [(Ctor (record field+))] *)
let is_inline_record (a : Sexp.t) = match a.node with List (Paren, k :: _) -> Sexp.ident_name k = Some "record" | _ -> false
let inline_refusal (at : Sexp.t) =
  diag "parse/bad-form" at ~fixes:[ hint "hand-write the function" ] "`derive` does not support inline record constructors"

(* a variant tydef holding an inline record constructor: that constructor *)
let inline_ctor_of (d : Sexp.t) =
  match d.node with
  | List (Paren, k :: cs) when Sexp.ident_name k = Some "|" ->
      List.find_opt (fun (c : Sexp.t) -> match c.node with List (Paren, _ :: args) -> List.exists is_inline_record args | _ -> false) cs
  | _ -> None

(* The members of a (type ..) form: (head, tydef, derive clause option). The type attributes after
   a head, (lint-allow ..) forms and the bare [once], are skipped. *)
let is_once_atom (a : Sexp.t) = Sexp.ident_name a = Some "once"

let rec skip_attrs = function
  | (a : Sexp.t) :: r when (match a.node with List (Paren, k :: _) -> Sexp.ident_name k = Some "lint-allow" | _ -> is_once_atom a) -> skip_attrs r
  | r -> r

let members (sx : Sexp.t) =
  let split rest = match rest with [] -> (None, []) | d :: r when is_derive d -> (Some d, r) | r -> (None, r) in
  let skip_allows = skip_attrs in
  match sx.node with
  | List (Paren, t :: h :: (_ :: _ as tail)) when Sexp.ident_name t = Some "type" && skip_allows tail <> [] ->
      let d, rest = match skip_allows tail with d :: r -> (d, r) | [] -> raise Shape in
      let clause, more = split rest in
      let other (a : Sexp.t) =
        match a.node with
        | List (Paren, k :: h :: (_ :: _ as tl)) when Sexp.ident_name k = Some "and" && skip_allows tl <> [] ->
            let d, r = match skip_allows tl with d :: r -> (d, r) | [] -> raise Shape in
            (
            match split r with c, [] -> (h, d, c) | _ -> raise Shape)
        | _ -> raise Shape
      in
      (h, d, clause) :: List.map other more
  | _ -> raise Shape

(* the heads of the members of a (type ..) form declared [once] (their attribute run holds [once]) *)
let once_heads (sx : Sexp.t) : Sexp.t list =
  let rec attrs_once = function
    | (a : Sexp.t) :: _ when is_once_atom a -> true
    | (a : Sexp.t) :: r when (match a.node with List (Paren, k :: _) -> Sexp.ident_name k = Some "lint-allow" | _ -> false) -> attrs_once r
    | _ -> false
  in
  match sx.node with
  | List (Paren, t :: h :: tail) when Sexp.ident_name t = Some "type" ->
      (if attrs_once tail then [ h ] else [])
      @ List.filter_map
          (fun (a : Sexp.t) ->
            match a.node with
            | List (Paren, k :: h :: tl) when Sexp.ident_name k = Some "and" && attrs_once tl -> Some h
            | _ -> None)
          tail
  | _ -> []

let parse_type_form (sx : Sexp.t) : (tyinfo list * string list, Diag.t list) result =
  match members sx with
  | exception Shape -> Error []  (* Core_parse reports the shape *)
  | ms -> (
      let clauses = List.filter_map (fun (_, _, c) -> c) ms in
      let names = List.concat_map derivers_of clauses in
      let unknown =
        List.filter_map
          (fun (n : Sexp.t) ->
            match Sexp.ident_name n with
            | Some s when List.mem s deriver_names -> None
            | _ ->
                let s = Sexp.to_string n in
                let fixes =
                  match nearest s deriver_names with
                  | Some c ->
                      [ { Diag.title = "use " ^ c; applicability = Maybe; kind = None; cls = Local;
                          edits = [ Replace { file = n.span.file; path = n.path; replace = c } ] } ]
                  | None -> [ hint ("derivers are " ^ String.concat ", " deriver_names) ]
                in
                Some (diag "expand/derive-unknown" n ~fixes (Printf.sprintf "unknown deriver `%s`" s)))
          names
      in
      let derivers =
        List.fold_left
          (fun acc (n : Sexp.t) -> match Sexp.ident_name n with Some s when not (List.mem s acc) -> acc @ [ s ] | _ -> acc)
          [] names
      in
      let first_clause = match clauses with c :: _ -> c | [] -> sx in
      let shown = String.concat ", " (List.map (Printf.sprintf "`%s`") derivers) in
      match List.map (fun (h, _, _) -> fst (tyhead h)) ms with
      | exception Shape -> Error []
      | group -> (
          let onces = once_heads sx in
          let parse_member (h, (d : Sexp.t), c) =
            let name, params = tyhead h in
            let derive_clause = Option.value c ~default:first_clause in
            let base = { name; params; def = d; derive_clause; fields = []; ctors = []; alias = None; group } in
            match d.node with
            | _ when List.memq h onces ->
                (* a derived function would use its argument as many values *)
                ( base,
                  [ diag "expand/derive-once" derive_clause
                      ~fixes:[ hint "write the observers by hand, taking the value as (borrow x)" ]
                      (Printf.sprintf "cannot derive %s for the once type `%s`: a derived function uses the value freely"
                         (if String.length shown > 48 then String.sub shown 0 45 ^ "..." else shown)
                         (if String.length name > 40 then String.sub name 0 37 ^ "..." else name)) ] )
            | List (Paren, k :: _) when Sexp.ident_name k = Some "gadt" ->
                ( base,
                  [ diag "expand/derive-gadt" sx ~fixes:[ hint "hand-write the function" ]
                      (Printf.sprintf "cannot derive %s for GADT `%s`: use a hand-written function" shown name) ] )
            | List (Paren, k :: fs) when Sexp.ident_name k = Some "record" ->
                let fields, ads = List.split (List.map parse_field fs) in
                let fds =
                  List.filter_map
                    (fun f ->
                      if f.opaque || not (has_arrow f.fty) then None
                      else
                        Some
                          (diag "expand/derive-function-field" f.fsx
                             ~fixes:
                               [ { title = "mark the field (opaque)"; applicability = Maybe; kind = None; cls = Local;
                                   edits = [ Insert_after { file = f.fty.span.file; path = f.fty.path; insert_after = "(opaque)" } ] } ]
                             (Printf.sprintf "cannot derive %s for the function-typed field `%s`; mark it (opaque)" shown f.fname)))
                    fields
                in
                ({ base with fields }, List.concat ads @ fds)
            | List (Paren, k :: cs) when Sexp.ident_name k = Some "|" ->
                let ctors = List.map parse_ctor cs in
                let cds =
                  List.filter_map
                    (fun c ->
                      if List.exists is_inline_record c.cargs then Some (inline_refusal c.csx)
                      else if List.exists has_arrow c.cargs then
                        Some
                          (diag "expand/derive-function-field" c.csx ~fixes:[ hint "hand-write the function" ]
                             (Printf.sprintf "cannot derive %s for constructor `%s`: it has a function-typed argument" shown c.cname))
                      else None)
                    ctors
                in
                ({ base with ctors }, cds)
            | _ ->
                let ds =
                  if has_arrow d then
                    [ diag "expand/derive-function-field" d ~fixes:[ hint "hand-write the function" ]
                        (Printf.sprintf "cannot derive %s for the function type `%s`" shown name) ]
                  else []
                in
                ({ base with alias = Some d }, ds)
          in
          match List.map parse_member ms with
          | exception Shape -> Error []
          | parsed ->
              let ds = unknown @ List.concat_map snd parsed in
              if ds <> [] then Error ds else Ok (List.map fst parsed, derivers)))

(* ---- support checks shared by the derivers ---- *)

let opaque_prelude = [ "Format.formatter"; "Eio.env"; "Gen.t"; "Yojson.Safe.t" ]

(* The module names the file being expanded declares, `(module Name ..)` at any depth (set once per
   file by the expander). A user module named like a prelude module owns its types, so the prelude
   special cases below (the provenance rows, [phantom_prelude]) apply only to a head whose first
   segment is not one of them. *)
let file_modules : string list ref = ref []

let rec declared_modules (s : Sexp.t) =
  match s.node with
  | List (Paren, h :: n :: rest) when Sexp.ident_name h = Some "module" -> (
      (match Sexp.ident_name n with Some m -> [ m ] | None -> []) @ List.concat_map declared_modules (n :: rest))
  | List (_, l) -> List.concat_map declared_modules l
  | Atom _ -> []

(* [n] names a prelude type: its module is not declared by the file *)
let prelude_named n =
  match String.index_opt n '.' with Some i -> not (List.mem (String.sub n 0 i) !file_modules) | None -> true
(* Provenance types: type name -> (refused derivers, the reason). The derivers
   not listed resolve to the prelude hooks (Req.equal-text, Html.pp-t, ...). Under `of-req-json`
   `Req.text` is the string leaf itself. *)
let provenance_refused : (string * (string list * string)) list =
  [ ( "Req.text",
      ( [ "show"; "yojson"; "sexp"; "gen" ],
        "`Req.text` holds request text; print it with `Req.unchecked` or mark the field `(opaque)`" ) );
    (* `route-params` too, so a secret never becomes a path, query or body value *)
    ( "Secret.t",
      ( [ "show"; "eq"; "compare"; "hash"; "yojson"; "sexp"; "gen"; "of-req-json"; "to-req-json"; "route-params" ] @ sql_derivers,
        "`Secret.t` is never printed, serialised, compared structurally or generated; mark the field `(opaque)`" ) );
    (* only `of-req-json` takes it, as its identity leaf (and `to-req-json`, writes it back
       with `Req.json-of-tree`); no prelude hook prints, serialises, compares or generates a request JSON tree *)
    ( "Req.json",
      ( [ "show"; "eq"; "compare"; "hash"; "yojson"; "sexp"; "gen" ],
        "`Req.json` is a request body; decode it with `(derive of-req-json)` or mark the field `(opaque)`" ) );
    ( "Html.t",
      ( [ "yojson"; "sexp"; "gen"; "of-req-json"; "to-req-json" ],
        "decode into `string` and build with `Html.text`/`Url.of-string?`" ) );
    ( "Idem.key",
      ( [ "eq"; "compare"; "hash"; "yojson"; "sexp"; "gen"; "of-req-json"; "to-req-json" ],
        "`Idem.key` is printed only; compare keys with `Idem.to-text` or mark the field `(opaque)`" ) );
    ( "Url.t",
      ( [ "yojson"; "sexp"; "gen"; "of-req-json"; "to-req-json" ],
        "decode into `string` and build with `Html.text`/`Url.of-string?`" ) );
    (* show/eq/compare/hash resolve to Digest.pp-t, equal-t, compare-t, hash-fold-t *)
    ( "Digest.t",
      ( [ "yojson"; "sexp"; "gen"; "of-req-json"; "to-req-json"; "route-params" ] @ sql_derivers,
        "`Digest.t` is bytes: store `Digest.to-hex` or mark the field `(opaque)`" ) );
    (* a view, a rule table and a process-local stamp are not data *)
    ( "Datetime.t",
      ( [ "yojson"; "sexp"; "of-req-json"; "to-req-json"; "gen" ] @ sql_derivers, "a view is not data: store the instant and the zone name" ) );
    ( "Tz.t", ( [ "eq"; "compare"; "hash"; "yojson"; "sexp"; "of-req-json"; "to-req-json"; "gen" ] @ sql_derivers, "store the zone name" ) );
    ( "Eio.Mono.stamp",
      ( [ "show"; "eq"; "compare"; "hash"; "yojson"; "sexp"; "of-req-json"; "to-req-json"; "route-params"; "gen" ] @ sql_derivers, "a monotonic stamp is process-local" ) );
    (* handles and wire values are not data; a config holds the password *)
    ("Sql.query", (deriver_names, "a query is a handle: build it where it is used, from its literal text"));
    ("Sql.conn", (deriver_names, "a connection is a once handle, not data"));
    ("Sql.pool", (deriver_names, "a pool is a handle, not data"));
    ("Sql.row", (deriver_names, "a row is undecoded wire data: decode it with `(derive sql-row)` and store the record"));
    ("Sql.value", (deriver_names, "a value is wire data: store the decoded field"));
    ("Sql.config", (deriver_names, "`Sql.config` holds the password (`Secret.t`): store the settings, build it with `Sql.make-config`"));
    (* the Mssql handles and config, twins of Sql's *)
    ("Mssql.query", (deriver_names, "a query is a handle: build it where it is used, from its literal text"));
    ("Mssql.conn", (deriver_names, "a connection is a once handle, not data"));
    ("Mssql.pool", (deriver_names, "a pool is a handle, not data"));
    ("Mssql.config", (deriver_names, "`Mssql.config` holds the password (`Secret.t`): store the settings, build it with `Mssql.make-config`")) ]

(* the reason [deriver] is refused on [ty], if some provenance type occurs anywhere in it *)
let rec provenance_reason ~deriver (ty : Sexp.t) : string option =
  match ty.node with
  | Atom (Ident, n) -> (
      match List.assoc_opt n provenance_refused with
      | Some (ds, why) when List.mem deriver ds && prelude_named n ->
          (* under of-req-json a body string is request text, so the minted types are built from Req.text *)
          if deriver = "of-req-json" && (n = "Html.t" || n = "Url.t") then
            Some "decode into `Req.text` and build with `Html.of-req`/`Url.of-req?`"
          else if deriver = "to-req-json" && (n = "Html.t" || n = "Url.t") then
            Some "it has no to-req-json hook: keep the text as `Req.text` in the encoded type"
          else if n = "Secret.t" && List.mem deriver sql_derivers then
            Some "`Secret.t` has no SQL encoding: hash a password before it is a parameter"
          else Some why
      | _ -> None)
  | List (_, kids) -> List.find_map (provenance_reason ~deriver) kids
  | _ -> None

let unsupported_heads = [ "ref"; "atomic"; "mutex"; "sendable" ]

(* The first sub-type no deriver can see through: (ref T), (atomic T), (mutex T), (sendable T),
   a refinement {x : T | p}, or an opaque prelude type. *)
let rec unsupported (ty : Sexp.t) : bool =
  match ty.node with
  | Atom (Ident, n) -> List.mem n opaque_prelude
  | List (Brace, _) -> true
  | List (Paren, h :: args) -> (
      match Sexp.ident_name h with
      | Some n when List.mem n unsupported_heads || List.mem n opaque_prelude -> true
      | Some "|" -> false  (* an error row: printed opaquely *)
      | _ -> List.exists unsupported args)
  | _ -> false

(* expand/derive-unsupported for every non-opaque field or constructor argument of [tis]. *)
let check_supported ~deriver (tis : tyinfo list) : Diag.t list =
  List.concat_map
    (fun ti ->
      List.filter_map
        (fun f ->
          if (not f.opaque) && provenance_reason ~deriver f.fty <> None then
            let why = Option.get (provenance_reason ~deriver f.fty) in
            Some
              (diag "expand/derive-unsupported" f.fsx ~fixes:[ hint "mark the field (opaque)" ]
                 (Printf.sprintf "`%s` cannot derive for field %s : %s: %s" deriver f.fname (Sexp.to_string f.fty) why))
          else if (not f.opaque) && unsupported f.fty then
            Some
              (diag "expand/derive-unsupported" f.fsx ~fixes:[ hint "mark the field (opaque)" ]
                 (Printf.sprintf "`%s` cannot derive for field %s : %s; mark it (opaque)" deriver f.fname
                    (Sexp.to_string f.fty)))
          else None)
        ti.fields
      @ List.filter_map
          (fun c ->
            match List.find_map (fun t -> Option.map (fun w -> (t, w)) (provenance_reason ~deriver t)) c.cargs with
            | Some (t, why) ->
                Some
                  (diag "expand/derive-unsupported" c.csx ~fixes:[ hint "hand-write the function" ]
                     (Printf.sprintf "`%s` cannot derive for constructor %s argument %s: %s" deriver c.cname
                        (Sexp.to_string t) why))
            | None -> (
            match List.find_opt unsupported c.cargs with
            | Some t ->
                Some
                  (diag "expand/derive-unsupported" c.csx ~fixes:[ hint "hand-write the function" ]
                     (Printf.sprintf "`%s` cannot derive for constructor %s argument %s; use a hand-written function"
                        deriver c.cname (Sexp.to_string t)))
            | None -> None))
          ti.ctors
      @
      match ti.alias with
      | Some t when provenance_reason ~deriver t <> None ->
          [ diag "expand/derive-unsupported" t ~fixes:[ hint "hand-write the function" ]
              (Printf.sprintf "`%s` cannot derive for type %s = %s: %s" deriver ti.name (Sexp.to_string t)
                 (Option.get (provenance_reason ~deriver t))) ]
      | Some t when unsupported t ->
          [ diag "expand/derive-unsupported" t ~fixes:[ hint "hand-write the function" ]
              (Printf.sprintf "`%s` cannot derive for type %s = %s; use a hand-written function" deriver ti.name
                 (Sexp.to_string t)) ]
      | _ -> [])
    tis

(* ---- the type walk ---- *)

(* Prelude types whose every parameter is a phantom: their hooks take no
   argument printer, so the walk drops the arguments, `(Datetime.t Tz.utc)` -> `Datetime.pp-t`. *)
let phantom_prelude = [ "Datetime.t"; "Tz.t" ]

(* [walk_ty ~kind ~params ~special ty]: the expression standing for [ty] in a deriver whose
   per-type functions are named [fn_name kind T].
   - a type parameter [a] -> [List.assoc a params];
   - [special recur head args] is asked first for every atom (args = []) and application, and
     handles the builtins (int, list, tuple, ...) of the deriver;
   - any other type [T] / [(T args)] / [M.T] -> [fn_name kind T] applied to the walks of args. *)
let rec walk_ty ~kind ~params ~(special : (Sexp.t -> Sexp.t) -> string -> Sexp.t list -> Sexp.t option) (ty : Sexp.t) :
    Sexp.t =
  let recur = walk_ty ~kind ~params ~special in
  match ty.node with
  | List (Paren, h :: _ :: _) when (match Sexp.ident_name h with Some n -> List.mem n phantom_prelude && prelude_named n | None -> false) ->
      atom (fn_name kind (Option.get (Sexp.ident_name h)))
  | Atom (Ident, a) when List.mem_assoc a params -> List.assoc a params
  | Atom (Ident, n) -> ( match special recur n [] with Some e -> e | None -> atom (fn_name kind n))
  | List (Paren, []) -> ( match special recur "unit" [] with Some e -> e | None -> atom (fn_name kind "unit"))
  | List (Paren, h :: args) -> (
      let n = Option.value (Sexp.ident_name h) ~default:"?" in
      match special recur n args with Some e -> e | None -> app (atom (fn_name kind n)) (List.map recur args))
  | _ -> atom (fn_name kind (Sexp.to_string ty))

(* ---- small builders and checks shared by the derivers ---- *)

let int_lit n = mk (Atom (Int, string_of_int n))
let bool_lit b = mk (Atom (Bool, if b then "true" else "false"))
let wild = atom "_"
let ann x t = list [ x; atom ":"; t ]
let arrow args r = form "->" (args @ [ r ])
let is_bare_lambda (h : Sexp.t) = Sexp.ident_name h = Some "lambda"

(* [apply f args]: f applied, flattening an application (equal-tree equal-a) into
   (equal-tree equal-a x y) *)
let apply (f : Sexp.t) args =
  match f.node with
  | List (Paren, h :: xs) when not (is_bare_lambda h) -> list ((h :: xs) @ args)
  | _ -> list (f :: args)


(* An iterator partially applied as the fn argument of another iterator, e.g. the inner
   (List.equal equal-t) of (List.equal (List.equal equal-t) a b), is neither a lambda nor a
   group member, so the termination check (04 §2) cannot relate its elements; the derivers
   eta-expand it into a lambda. *)
let partial_iter heads (e : Sexp.t) = match head_name e with Some h -> List.mem h heads | None -> false

let mkvars mark prefix n = List.init n (fun i -> marked mark (prefix ^ string_of_int i))
let ctor_pat c vars = if vars = [] then atom c.cname else list (atom c.cname :: vars)
(* fields that take part: not (opaque) *)
let live fs = List.filter (fun f -> not f.opaque) fs

(* ---- the unsupported check: an error row cannot be compared or serialised, unlike shown ---- *)

let rec has_row (ty : Sexp.t) =
  match ty.node with
  | List (Paren, h :: args) -> Sexp.ident_name h = Some "|" || List.exists has_row args
  | _ -> false

let check_no_rows ~deriver tis =
  match check_supported ~deriver tis with
  | _ :: _ as ds -> ds
  | [] ->
      let bad ?fixes at msg = diag ?fixes "expand/derive-unsupported" at msg in
      List.concat_map
        (fun ti ->
          List.filter_map
            (fun f ->
              if (not f.opaque) && has_row f.fty then
                Some
                  (bad f.fsx ~fixes:[ hint "mark the field (opaque)" ]
                     (Printf.sprintf "`%s` cannot derive for field %s : %s (an error row); mark it (opaque)" deriver
                        f.fname (Sexp.to_string f.fty)))
              else None)
            ti.fields
          @ List.filter_map
              (fun c ->
                match List.find_opt has_row c.cargs with
                | Some t ->
                    Some
                      (bad c.csx ~fixes:[ hint "hand-write the function" ]
                         (Printf.sprintf "`%s` cannot derive for constructor %s argument %s (an error row); use a hand-written function"
                            deriver c.cname (Sexp.to_string t)))
                | None -> None)
              ti.ctors
          @
          match ti.alias with
          | Some t when has_row t ->
              [ bad t ~fixes:[ hint "hand-write the function" ]
                  (Printf.sprintf "`%s` cannot derive for type %s = %s (an error row); use a hand-written function" deriver
                     ti.name (Sexp.to_string t)) ]
          | _ -> [])
        tis
