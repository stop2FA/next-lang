(* The trust surface of a typed file: see trust.mli. *)

open Tast

(* The root expressions of the file: fn, measure, val, test and property bodies and contracts,
   module and functor bodies included, in source order. *)
let rec roots acc = function
  | TFn fs -> List.fold_left (fun acc (f : fn) -> List.rev_append (f.body :: List.map snd f.contracts) acc) acc fs
  | TMeasure f -> List.rev_append (f.body :: List.map snd f.contracts) acc
  | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> body :: acc
  | TProperty p -> List.rev_append (List.map snd p.binds @ [ p.body ]) acc
  | TModule { body; _ } | TFunctor { body; _ } -> List.fold_left roots acc body
  | TPred _ | TQualifier _ | TInvariant _ | TType _ | TModuleApp _ | TSig _ | TOpen _ -> acc

let nodes (f : file) =
  let acc = ref [] in
  List.iter (Infer.iter_expr (fun e -> acc := e :: !acc)) (List.rev (List.fold_left roots [] f.tops));
  List.rev !acc

let by_position (a, _) (b, _) = compare (a.Loc.start.off, a.Loc.stop.off) (b.Loc.start.off, b.Loc.stop.off)

let assumes (f : file) =
  List.stable_sort by_position (List.filter_map (fun e -> match e.e with Assume _ -> Some (e.loc, e.path) | _ -> None) (nodes f))

(* A use of an interop value: [def] is [None] and [ml] its OCaml name (a local never has a dot). *)
let nli_uses (f : file) =
  let refined = Boundary.refined f in
  let uses =
    List.filter_map
      (fun e ->
        match e.e with
        | Var { ml; def = None; lemma = false; _ } -> (
            match List.find_opt (fun (r : Env.refined) -> r.rml = ml) refined with
            | Some r -> Some ((e.loc, e.path), r.rname)
            | None -> None)
        | _ -> None)
      (nodes f)
  in
  let uses = List.stable_sort (fun (a, _) (b, _) -> by_position a b) uses in
  List.fold_left
    (fun acc ((sp, path), n) -> if List.exists (fun (m, _, _) -> m = n) acc then acc else acc @ [ (n, sp, path) ])
    [] uses

let nli_refined f = List.length (nli_uses f)

(* 06 §5: the unrefined user .nli items marked (pure) that lemma-reachable code calls or passes
   on, each once at its first use, in source order: (dotted name, the item, span, path). Their
   purity and totality are trusted; a refined one is already among {!nli_uses}. *)
let nli_pure_uses (f : file) =
  let refined = Boundary.refined f in
  let uses =
    List.filter_map
      (fun ((e : expr), (vi : Env.value_info)) ->
        match (e.e, vi.origin) with
        | Var { ml; path; _ }, `Import _ when List.mem Nli.Pure vi.attrs && not (List.exists (fun (r : Env.refined) -> r.rml = ml) refined) ->
            (* the default OCaml name is the dotted nl name; a shimmed item keeps its nl path *)
            let name =
              if List.exists (function Nli.Shim _ -> true | _ -> false) vi.attrs then
                String.concat "." (path @ [ (match String.rindex_opt ml '.' with Some i -> String.sub ml (i + 1) (String.length ml - i - 1) | None -> ml) ])
              else ml
            in
            Some (ml, (name, vi, e.loc, e.path))
        | _ -> None)
      (Total.lemma_nli_uses f)
  in
  let uses = List.stable_sort (fun (_, (_, _, a, _)) (_, (_, _, b, _)) -> compare (a.Loc.start.off, a.Loc.stop.off) (b.Loc.start.off, b.Loc.stop.off)) uses in
  List.fold_left (fun acc (ml, u) -> if List.exists (fun (m, _) -> m = ml) acc then acc else acc @ [ (ml, u) ]) [] uses |> List.map snd

(* the bodiless .nli lemmas the file calls: each use's lemma name (as the .nli item
   names it), its .nli file and the use's span and path, in source order. *)
let nli_lemma_uses (f : file) =
  List.stable_sort by_position
    (List.filter_map
       (fun e ->
         match e.e with
         | Var { lemma = true; nli = Some { origin = (`Import _ | `Prelude) as o; _ }; ml; _ } ->
             let name = match String.rindex_opt ml '.' with Some i -> String.sub ml (i + 1) (String.length ml - i - 1) | None -> ml in
             let file = match o with `Import p -> p | `Prelude -> "prelude" in
             Some (e.loc, (ml, name, file, e.path))
         | _ -> None)
       (nodes f))
  |> List.map (fun (sp, (ml, name, file, path)) -> (ml, name, file, sp, path))

(* each assumed .nli lemma once, at its first use *)
let nli_lemmas (f : file) =
  List.fold_left
    (fun acc ((ml, _, _, _, _) as u) -> if List.exists (fun (m, _, _, _, _) -> m = ml) acc then acc else acc @ [ u ])
    [] (nli_lemma_uses f)

(* each call site of the prelude escapes [Req.unchecked], [Html.raw], [Secret.reveal],
   [Https.origin-of-config?] and [Https.get-url?], and each distinct audited item of an imported .nli whose
   shape needed the audit ([Nli.Provenance], sendable or not) at its first use, in source order: kind,
   span, path, item name, the audit reason of an .nli item. An .nli item is named and deduplicated by
   its nl path ([vpath]), not its OCaml shim. *)
let provenance_sites (f : file) =
  let escape = function
    | "Nl_rt.Req.unchecked" -> Some ("unchecked", "Req.unchecked")
    | "Nl_rt.Html.raw" -> Some ("raw", "Html.raw")
    | "Nl_rt.Secret.reveal" -> Some ("reveal", "Secret.reveal")
    (* a host from configuration, parsed at run time instead of at check time *)
    | "Nl_rt_https.origin_opt" -> Some ("origin_of_config", "Https.origin-of-config?")
    (* a GET of a run-time URL, the same escape class *)
    | "Nl_rt_https.get_url_opt" -> Some ("get_url", "Https.get-url?")
    | _ -> None
  in
  let sites =
    List.filter_map
      (fun (e : expr) ->
        match e.e with
        | Var { nli = Some vi; ml; _ } -> (
            match vi.origin with
            | `Prelude -> Option.map (fun (k, n) -> (k, e, n, None, ml)) (escape vi.ml_name)
            | `Import rel -> (
                let reason = List.find_map (function Nli.Audit r -> Some r | _ -> None) vi.attrs in
                match reason with
                | Some r when List.mem Nli.Provenance vi.attrs ->
                    let name = String.concat "." vi.vpath in
                    Some ("nli", e, name, Some r, rel ^ "\000" ^ name)
                | _ -> None)
            | `User _ -> None)
        | _ -> None)
      (nodes f)
  in
  let sites = List.stable_sort (fun (_, (a : expr), _, _, _) (_, (b : expr), _, _, _) -> by_position (a.loc, ()) (b.loc, ())) sites in
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun (k, (e : expr), name, reason, key) ->
      if k = "nli" && Hashtbl.mem seen key then None
      else begin
        if k = "nli" then Hashtbl.add seen key ();
        Some (k, e.loc, e.path, name, reason)
      end)
    sites

(* the (paid n) items of the file's imported user .nli files *)
let paid (f : Tast.file) = List.length (List.concat_map (fun (i : Tast.import) -> List.filter (function Nli.NVal { attrs; _ } -> Nli.paid_of attrs <> None | Nli.NType _ -> false) i.iitems) f.imports)

(* the items of the file's imported user .nli files carrying any (catch ..)
   kind, used or not, once per import (summed over files like [paid]): the .nli file (the item's span,
   normalised as nl scope keys it), the item's name, its kind *)
let catch_items (f : Tast.file) =
  List.concat_map
    (fun (i : Tast.import) ->
      List.filter_map
        (function
          | Nli.NVal { name; attrs; span; _ } -> Option.map (fun k -> (Source.lexical span.Loc.file, name, k)) (Nli.catch_kind_of attrs)
          | Nli.NType _ -> None)
        i.iitems)
    f.imports

let nli_catch f = List.length (catch_items f)

(* the policy escapes, (kind, site, text): every (sql-unchecked KIND "reason") val of the file
   (unchecked); every global-read, link and global clause, bodiless procedure contract and (reads unchecked)
   switch of its imported policies (global-read, link, procedure, global, reads-unchecked); every FK into a
   tenant table that no clause checks (fk-unchecked); and every mint-constant. [nl audit --sql] lists them,
   trust.sql_unchecked counts them;
   direct imports only, by design: a policy governs exactly the files that import it, so an .nli reached only
   through another module is neither checked nor counted here *)
let sql_items0 (f : Tast.file) =
  let vals =
    List.concat_map
      (fun (path, (body : Tast.expr), ks) ->
        (* an attribute that is itself an error (not on a query val, a kind twice) is no escape *)
        let kinds = List.map fst ks in
        if (not (Sql_check.is_query_val body)) || Sql_check.query_apps body > 1 || List.length (List.sort_uniq compare kinds) <> List.length kinds then []
        else List.map (fun (k, r) -> ("unchecked", body.loc, Printf.sprintf "%s: %s: %s" (String.concat "." path) k r)) ks)
      (Sql_check.unchecked_items f)
  in
  let reads =
    List.concat_map
      (fun (i : Tast.import) ->
        List.concat_map
          (fun (p : Sql_policy_item.t) ->
            List.filter_map
              (fun (c : Sql_policy_item.clause) ->
                match c.c with
                | Global_read { table; columns; reason } ->
                    Some ("global-read", c.cspan, Printf.sprintf "%s %s (%s): %s" p.name table (String.concat " " columns) reason)
                | Link t ->
                    (* a declared relaxation, counted like a global read *)
                    let vias = List.concat_map (fun (x : Sql_policy_item.clause) -> match x.c with Owned (t', l) when t' = t -> List.map fst l | _ -> []) p.clauses in
                    Some ("link", c.cspan, Printf.sprintf "%s %s: a delete needs any one via (%s)" p.name t (String.concat " " vias))
                | Procedure { pname; body = None; pwrites; _ } ->
                    (* a contract with no body text is trusted, not checked *)
                    Some ("procedure", c.cspan, Printf.sprintf "%s %s: a trusted contract, no body (writes %s)" p.name pname (if pwrites = [] then "nothing" else String.concat " " pwrites))
                | Global { table; reason } -> Some ("global", c.cspan, Printf.sprintf "%s %s: %s" p.name table reason)
                | Reads `Unchecked ->
                    (* the switch drops every read obligation of every table *)
                    Some ("reads-unchecked", c.cspan, Printf.sprintf "%s: (reads unchecked): no read of any table is checked" p.name)
                | _ -> None)
              p.clauses
            (* an FK into a tenant table that no clause checks, at the policy *)
            @ (match Sql_policy_item.load p with
              | Ok sc ->
                  List.map
                    (fun (t, c, rt) -> ("fk-unchecked", p.span, Printf.sprintf "%s %s.%s -> %s: no (ref ..) clause, a written value is not checked" p.name t c rt))
                    (Sql_policy_item.unchecked_refs p sc)
              | Error _ -> []))
          i.ipolicies)
      f.imports
  in
  (* every constant producer of a policy TYPE (a mint-constant) is a principal no deployment chose *)
  vals @ reads @ List.filter (fun (k, _, _) -> k = "mint-constant") (Sql_policy.mints f)

(* under a policy, these vals of an imported .nli (hand OCaml, or another
   compilation unit) are listed and counted, (kind, site, text), each read on its CONVERTED type scheme (what the type
   checker uses: aliases of the .nli expanded, a lowercase name the .nli does not declare a variable, as
   [Env.convert_ty] reads it): an ocaml-sql val, whose converted type names Sql/Mssql query, conn or pool or a policy
   TYPE, directly or through a type of any imported .nli or of the program itself (an alias, record or variant that
   reaches one, followed across the imports and the file's own modules to a fixed point); and an ocaml-poly val, whose scheme quantifies any type variable (in an
   argument, a callback's argument or the result): hand OCaml may cast at that variable, so it may hand the program
   any type, a policy TYPE included. Nothing else about hand OCaml is listed. An .nli type definition holds no
   variable outside its head (Nli.head_free_vars) *)
let ocaml_sql_items (f : Tast.file) =
  match List.concat_map (fun (i : Tast.import) -> i.ipolicies) f.imports with
  | [] -> []
  | p :: _ ->
      let tys = List.filter_map (fun (c : Sql_policy_item.clause) -> match c.c with Staff_clause { ty; _ } | Principal_param { ty; _ } -> Some ty | _ -> None) p.clauses in
      let sqlish = List.concat_map (fun m -> List.map (fun n -> m ^ "." ^ n) [ "query"; "conn"; "pool" ]) [ "Sql"; "Mssql" ] in
      let rec tys_of (t : Ast.ty) =
        match t with
        | TName (mp, n, l) -> String.concat "." (mp @ [ n ]) :: List.concat_map tys_of l
        | TVar v -> [ v ]
        | TTuple l -> List.concat_map tys_of l
        | TArrow (ps, r) -> List.concat_map (fun (_, t) -> tys_of t) ps @ tys_of r
        | TRefine (_, t, _) | TSendable t -> tys_of t
        | TResult (t, RowType e) -> tys_of t @ tys_of e
        | TResult (t, Row l) -> tys_of t @ List.concat_map (fun (_, ts) -> List.concat_map tys_of ts) l
      in
      (* the type names of a converted type, by their dotted paths ([Mssql.query], an import's own [Db.t]) *)
      let rec names_of (t : Ty.t) =
        match Ty.repr t with
        | TCon (pth, l) -> String.concat "." (pth.modpath @ [ pth.name ]) :: List.concat_map names_of l
        | TVar _ -> []
        | TArrow (_, a, b) -> names_of a @ names_of b
        | TTuple l -> List.concat_map names_of l
        | TRow r -> row_names r
      and row_names (r : Ty.row) =
        List.concat_map (fun (_, p) -> match p with Some t -> names_of t | None -> []) r.tags
        @ match r.rest with RVar { contents = RLink r' } -> row_names r' | _ -> []
      in
      (* the written names the conversion made variables of (the message names them) *)
      let rec vars_of own (t : Ast.ty) =
        match t with
        | TVar v -> if List.mem v own then [] else [ v ]
        | TName (_, _, l) | TTuple l -> List.concat_map (vars_of own) l
        | TArrow (ps, r) -> List.concat_map (fun (_, t) -> vars_of own t) ps @ vars_of own r
        | TRefine (_, t, _) | TSendable t -> vars_of own t
        | TResult (t, RowType e) -> vars_of own t @ vars_of own e
        | TResult (t, Row l) -> vars_of own t @ List.concat_map (fun (_, ts) -> List.concat_map (vars_of own) ts) l
      in
      let own (i : Tast.import) = List.filter_map (function Nli.NType { name; _ } -> Some name | _ -> None) i.iitems in
      (* an import's own type by its qualified name, so another .nli's `M.t` meets it *)
      let q (i : Tast.import) n = if List.mem n (own i) then i.imodule ^ "." ^ n else n in
      let inner_of (d : Ast.tydef) =
        match d with
        | Ast.Alias t -> tys_of t
        | Record fs -> List.concat_map (fun (x : Ast.field) -> tys_of x.fty) fs
        | Variant (cs, rs) -> List.concat_map (fun (_, ts) -> List.concat_map tys_of ts) cs @ List.concat_map (fun (_, fs) -> List.concat_map (fun (x : Ast.field) -> tys_of x.fty) fs) rs
        | Gadt gs -> List.concat_map (fun (g : Ast.gctor) -> tys_of g.gresult @ List.concat_map (fun (_, t) -> tys_of t) g.gargs) gs
      in
      let defs =
        List.concat_map
          (fun (i : Tast.import) ->
            List.filter_map
              (function Nli.NType { name; def = Some d; _ } -> Some (q i name, List.map (q i) (inner_of d)) | _ -> None)
              i.iitems)
          f.imports
      in
      (* the program's own type definitions too, by their module path ([W.h]): an .nli's dotted name it
         does not declare stays the written path ([Env.convert_ty]), which is the file's own type of that path. A name
         written inside module [M.N] may be [M.N]'s, [M]'s or the file's: each reading is kept *)
      let rec own_defs mp tops =
        List.concat_map
          (function
            | Tast.TType ds ->
                List.filter_map
                  (fun (d : Ast.tydecl) ->
                    let readings n = List.init (List.length mp + 1) (fun k -> String.concat "." (List.filteri (fun j _ -> j < k) mp @ [ n ])) in
                    Some (String.concat "." (mp @ [ d.tname.name ]), List.concat_map readings (inner_of d.tdef)))
                  ds
            | Tast.TModule { name; body; _ } | Tast.TFunctor { name; body; _ } -> own_defs (mp @ [ name ]) body
            | _ -> [])
          tops
      in
      let defs = defs @ own_defs [] f.tops in
      let bad = ref (sqlish @ tys) in
      let grow () = List.iter (fun (n, inner) -> if (not (List.mem n !bad)) && List.exists (fun x -> List.mem x !bad) inner then bad := n :: !bad) defs in
      List.iter (fun _ -> grow ()) defs;
      List.concat_map
        (fun (i : Tast.import) ->
          let scheme_of = Env.import_val_scheme ~modpath:(String.split_on_char '.' i.imodule) i.iitems in
          List.filter_map
            (function
              | Nli.NVal { name; ty; span; _ } ->
                  (* no prelude-name exemption; a variable is what the scheme quantifies *)
                  let sch = scheme_of ty in
                  let vars = if sch.vars = [] && sch.rvars = [] then [] else match vars_of (own i) ty with [] -> [ "_" ] | l -> l in
                  if List.exists (fun x -> List.mem x !bad) (names_of sch.body) then
                    Some ("ocaml-sql", span, Printf.sprintf "%s %s.%s: hand OCaml behind an .nli hands the program a query, connection, pool or principal; outside every proof" p.name i.imodule name)
                  else if vars <> [] then
                    Some ("ocaml-poly", span, Printf.sprintf "%s %s.%s: hand OCaml behind an .nli with a type variable (%s) may cast to any type, a principal included; outside every proof" p.name i.imodule name (String.concat " " (List.sort_uniq compare vars)))
                  else None
              | Nli.NType _ -> None)
            i.iitems)
        f.imports

let sql_items f = sql_items0 f @ ocaml_sql_items f

(* what [nl audit --sql] lists: the counted items, then each producer of a policy TYPE from the
   deployment environment (a mint-deploy, listed and not counted) *)
let sql_listed (f : Tast.file) = sql_items f @ List.filter (fun (k, _, _) -> k = "mint-deploy") (Sql_policy.mints f)

(* the literals Sql_policy.covered counts, hand-written (the node is no output of
   sql-queries) then built *)
let sql_sites ~site f =
  List.partition (fun (_, p) -> match site p with Some ("sql-queries", _) -> false | _ -> true) (Sql_policy.covered_sites f)

(* every hand site not escaped, with the sql/* error codes at it (sorted, none when it proved) *)
let sql_hand_verdicts ~site f (diags : Diag.t list) =
  let hand, _ = sql_sites ~site f in
  let escaped =
    List.concat_map
      (fun (_, body, kinds) -> if List.mem_assoc "access" kinds then List.map (fun (e : Tast.expr) -> e.path) (Sql_check.escaped_nodes body) else [])
      (Sql_check.unchecked_items f)
  in
  let rec is_prefix a b = match (a, b) with [], _ -> true | x :: a, y :: b -> x = y && is_prefix a b | _ -> false in
  let parent p = match List.rev p with _ :: r -> List.rev r | [] -> [] in
  let refusals p =
    List.sort_uniq compare
      (List.filter_map
         (fun (d : Diag.t) -> if Diag.is_error d && String.starts_with ~prefix:"sql/" d.code && is_prefix (parent p) d.primary.path then Some d.code else None)
         diags)
  in
  List.filter_map (fun (s, p) -> if List.mem p escaped then None else Some (s, p, refusals p)) hand

(* the hand sites the text checker proved, given the file's diagnostics after a decided policy phase: not escaped by
   (sql-unchecked access ..), and no sql/* error at the literal or at its constructor's other arguments *)
let sql_hand_proved ~site f (diags : Diag.t list) =
  List.filter_map (fun (s, p, codes) -> if codes = [] then Some (s, p) else None) (sql_hand_verdicts ~site f diags)

let count ?site ?call_span ~core f =
  let unsafe_sendable, audited = Send.trust f in
  { Diag.assumed = List.length (assumes f) + List.length (nli_lemmas f); nli_refined = nli_refined f; partial = List.length (Total.partials core); unsafe_sendable; audited; lint_allowed = Lint.allow_count ?site ?call_span f; provenance = List.length (provenance_sites f); paid = paid f;
    nli_catch = nli_catch f; sql_unchecked = List.length (sql_items f); sql_skipped = 0; sql_hand = 0; sql_built_unproved = 0 }

let deny f =
  List.map
    (fun (span, path) ->
      Diag.make ~code:"refine/assume-denied" ~span ~path
        ~fixes:[ { Diag.title = "replace the assume with an assert, or prove the fact"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
        "assume is denied by --deny-assume")
    (assumes f)
  @ List.map
      (fun (_, name, file, span, path) ->
        Diag.make ~code:"refine/assume-denied" ~span ~path
          ~fixes:[ { Diag.title = "prove the fact with a (lemma ..) that has a body"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
          (Printf.sprintf "lemma `%s` is assumed from `%s`" name file))
      (nli_lemma_uses f)
