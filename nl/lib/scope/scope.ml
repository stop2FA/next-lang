(* nl scope: the review surface of a set of nl files as one deterministic snapshot. See scope.mli. Every
   list is sorted bytewise and deduplicated, no Hashtbl order reaches the output, and paths are the FILE
   arguments lexically normalised (never made absolute). Call sites are counted on the value's OCaml name
   ([vi.ml_name]) over [Trust.nodes], so macro and deriver output is counted too. *)

open Tast

(* ---------- the snapshot as a tree: every leaf an int or a sorted string list ---------- *)

type node = Count of int | Names of string list | Obj of (string * node) list

type t = { files : string list; target : Target.t; untyped : string list; body : (string * node) list }

(* ---------- paths and keys ---------- *)

(* lexical: empty and [.] segments dropped, [..] kept, relative or absolute as given *)
let normalise = Source.lexical

(* an imported .nli as the checker resolves it (Nli.import_path) *)
let resolve ~file rel = normalise (Nli.import_path ~file rel)

let dotted = String.concat "."

(* the fields of a [sql.queries] row *)
let query_fields = [ "dialect"; "policy"; "reads"; "writes"; "check" ]

(* a built literal's row also has [principal], listed after [check]; a hand row never has it *)
let built_fields = query_fields @ [ "principal" ]

let rec drop n l = if n <= 0 then l else match l with _ :: r -> drop (n - 1) r | [] -> []

let rec is_prefix pre l = match (pre, l) with [], _ -> true | x :: p, y :: r -> x = y && is_prefix p r | _ -> false

let import_path (i : import) = String.split_on_char '.' i.imodule

(* the import whose module path prefixes the nl path [vp], with the item name as written ([Net.listen]) *)
let import_item (f : file) (vp : string list) =
  List.find_map
    (fun (i : import) ->
      let mp = import_path i in
      if List.length vp > List.length mp && is_prefix mp vp then Some (i, dotted (drop (List.length mp) vp)) else None)
    f.imports

(* ---------- the prelude's OCaml names by nl name ---------- *)

let prelude_ml =
  lazy
    (let tbl = Hashtbl.create 512 in
     List.iter
       (fun (mname, src) ->
         let file = (if mname = "" then "stdlib" else String.uncapitalize_ascii mname) ^ ".nli" in
         let mp = if mname = "" then [] else [ mname ] in
         match Nli.parse ~prelude:true ~file src with
         | Ok items ->
             List.iter
               (function
                 | Nli.NVal { name; attrs; _ } -> Hashtbl.replace tbl (dotted (mp @ [ name ])) (Env.nli_ml_name ~modpath:mp name attrs)
                 | Nli.NType _ -> ())
               items
         | Error _ -> ())
       Nli.prelude_files;
     tbl)

let ml_of nl = match Hashtbl.find_opt (Lazy.force prelude_ml) nl with Some m -> m | None -> invalid_arg ("Scope: no prelude value " ^ nl)

(* ---------- the fixed counted names ---------- *)

let pg_counts = [ ("read", [ "Sql.read-query" ]); ("write", [ "Sql.write-query" ]) ]
let mssql_counts = [ ("read", [ "Mssql.read-query"; "Mssql.read-batch-query"; "Mssql.read-flat-query" ]); ("write", [ "Mssql.write-query" ]); ("batch", [ "Mssql.batch-query" ]) ]

let run_counts d =
  [ ("exec", [ d ^ ".exec" ]); ("exec_count", [ d ^ ".exec-count" ]); ("fetch", [ d ^ ".fetch"; d ^ ".fetch-first?" ]);
    ("transaction", [ d ^ ".transaction" ]) ]

(* a listening server is review surface, so the Web servers count here too *)
let web_server_keys = [ "Web.serve"; "Web.serve-flow"; "Web.serve-stdio" ]
let network_keys = [ "Eio.Net.listen"; "Eio.Net.accept"; "Eio.Net.connect"; "Ui.fetch"; "Ui.load" ] @ web_server_keys

(* the outbound client's sites, named keys after the Web servers; one key may count several heads *)
let https_counts =
  [ ("https_clients", [ "Https.client"; "Https.client-of-env"; "Https.client-of-net" ]); ("https_sends", [ "Https.send" ]);
    ("https_test_clients", [ "Https.Test.client"; "Https.Test.install" ]); ("https_with_quota", [ "Https.with-quota" ]) ]

let https_keys = List.map fst https_counts
let secret_keys = [ "Secret.of-string"; "Secret.of-env?"; "Secret.reveal" ]

let maker_keys =
  [ "Bounded.Cache.make"; "Bounded.Queue.make"; "Eio.Flight.make"; "Eio.Disk.make"; "Eio.Semaphore.make"; "Mutex.new";
    "Atomic.make"; "Lazy.cell"; "Hashtbl.create"; "Stream.make"; "Quota.make" ]

(* the methods a route may take, the fixed keys of routes.methods *)
let route_methods = [ "Get"; "Head"; "Post"; "Put"; "Patch"; "Delete" ]

let lock_keys = [ "Mutex.with_lock"; "Mutex.swap_lock" ]
let flight_keys = [ "Eio.Flight.get" ]

(* the OCaml names a user .nli val reaching the network mentions (a labelled heuristic); [Pgx] is
   listed so that an admitted wrapper path such as Mylib.Pgx.connect is named (the exact driver heads are
   refused as shims) *)
let net_markers = [ "Eio.Net"; "Cohttp"; "Unix.open_connection"; "Http"; "Tds_conn"; "Nl_rt_tds"; "Pgx" ]

(* the state types a val's type may mention (through aliases) *)
let state_types =
  [ ([ "Bounded"; "Cache" ], "t"); ([ "Bounded"; "Queue" ], "t"); ([ "Eio"; "Flight" ], "t"); ([ "Eio"; "Disk" ], "t");
    ([ "Eio" ], "sem"); ([ "Stream" ], "t"); ([ "Lazy" ], "t"); ([ "Quota" ], "t"); ([], "mutex"); ([], "atomic"); ([], "ref") ]

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

(* ---------- the accumulator: counts and name sets by path ---------- *)

type acc = { counts : (string list, int) Hashtbl.t; names : (string list, (string, unit) Hashtbl.t) Hashtbl.t }

let add_count acc path n = Hashtbl.replace acc.counts path (n + Option.value (Hashtbl.find_opt acc.counts path) ~default:0)

let add_name acc path name =
  let s = match Hashtbl.find_opt acc.names path with Some s -> s | None -> let s = Hashtbl.create 8 in Hashtbl.replace acc.names path s; s in
  Hashtbl.replace s name ()

let count acc path = Option.value (Hashtbl.find_opt acc.counts path) ~default:0

let names acc path =
  match Hashtbl.find_opt acc.names path with
  | Some s -> List.sort compare (Hashtbl.fold (fun k () l -> k :: l) s [])
  | None -> []

(* the keys under [prefix] (one level), sorted *)
let keys_under tbl prefix =
  let n = List.length prefix in
  List.sort_uniq compare
    (Hashtbl.fold (fun p _ l -> if List.length p = n + 1 && is_prefix prefix p then List.nth p n :: l else l) tbl [])

(* ---------- one typed file ---------- *)

let rec type_mentions ~decl_of depth (t : Ty.t) =
  match Ty.repr t with
  | Ty.TCon (p, args) ->
      List.mem (p.modpath, p.name) state_types
      || List.exists (type_mentions ~decl_of depth) args
      || (depth < 8 && match decl_of p with Some (Ast.Alias a) -> ast_mentions ~decl_of (depth + 1) a | _ -> false)
  | TTuple ts -> List.exists (type_mentions ~decl_of depth) ts
  | _ -> false

and ast_mentions ~decl_of depth (t : Ast.ty) =
  match t with
  | TName (mp, n, args) ->
      List.mem (mp, n) state_types
      || List.exists (ast_mentions ~decl_of depth) args
      || (depth < 8 && match decl_of { Ty.modpath = mp; name = n } with Some (Ast.Alias a) -> ast_mentions ~decl_of (depth + 1) a | _ -> false)
  | TVar n -> depth < 8 && (match decl_of { Ty.modpath = []; name = n } with Some (Ast.Alias a) -> ast_mentions ~decl_of (depth + 1) a | _ -> false)
  | TTuple ts -> List.exists (ast_mentions ~decl_of depth) ts
  | TRefine (_, a, _) | TSendable a -> ast_mentions ~decl_of depth a
  | TArrow _ | TResult _ -> false

(* the dialect and mode of a query type: (["Sql"] | ["Mssql"], `Read | `Write) *)
let query_kind (t : Ty.t) =
  match Ty.repr t with
  | Ty.TCon ({ modpath = [ ("Sql" | "Mssql") as d ]; name = "query" }, [ _; _; m ]) -> (
      match Ty.repr m with
      | Ty.TCon ({ modpath = [ "Sql" ]; name = "read" }, []) -> Some ((if d = "Sql" then "pg" else "mssql"), `Read)
      | Ty.TCon ({ modpath = [ "Sql" ]; name = "write" }, [ _ ]) -> Some ((if d = "Sql" then "pg" else "mssql"), `Write)
      | _ -> None)
  | _ -> None

(* the field-level (lint-allow NAME "reason") attributes of a record field *)
let field_allows (fl : Ast.field) =
  List.filter_map
    (fun (a : Sexp.t) ->
      match a.node with
      | List (Paren, [ { node = Atom (Ident, "lint-allow"); _ }; { node = Atom (Ident, n); _ }; { node = Atom (String, r); _ } ]) ->
          Some (n, Option.value (Sexp.string_value r) ~default:r)
      | _ -> None)
    fl.fattrs

let collect acc ~file (a : Driver.analysis) (f : file) =
  let key name = file ^ ":" ^ name in
  let import_key (i : import) item = resolve ~file i.inli ^ ":" ^ item in
  (* a type path of the file or of an import; a functor parameter's ([$..]) is None *)
  let type_key (p : Ty.path) =
    match p.modpath with
    | m :: _ when String.length m > 0 && m.[0] = '$' -> None
    | _ -> (
        let full = p.modpath @ [ p.name ] in
        let owned =
          List.find_map
            (fun (i : import) ->
              let mp = import_path i in
              if List.length full > List.length mp && is_prefix mp full then
                let item = dotted (drop (List.length mp) full) in
                if List.exists (function Nli.NType { name; _ } -> name = item | Nli.NVal _ -> false) i.iitems then Some (import_key i item) else None
              else None)
            f.imports
        in
        match owned with Some k -> Some k | None -> Some (key (dotted full)))
  in
  (* an imported value by its nl path; the dotted path when no import owns it *)
  let value_key vp = match import_item f vp with Some (i, item) -> import_key i item | None -> dotted vp in
  let nodes = Trust.nodes f in
  let mls = Hashtbl.create 64 in
  List.iter
    (fun (e : expr) -> match e.e with Var { nli = Some vi; _ } -> Hashtbl.replace mls vi.ml_name (1 + Option.value (Hashtbl.find_opt mls vi.ml_name) ~default:0) | _ -> ())
    nodes;
  let uses nls = List.fold_left (fun n nl -> n + Option.value (Hashtbl.find_opt mls (ml_of nl)) ~default:0) 0 nls in
  let fixed path keys = List.iter (fun k -> add_count acc (path @ [ k ]) (uses [ k ])) keys in
  (* imports *)
  List.iter
    (fun (i : import) ->
      let nli = resolve ~file i.inli in
      add_name acc [ "imports"; "modules" ] nli;
      let mp = import_path i in
      List.iter
        (fun item ->
          let name, attrs, is_val = match item with Nli.NType { name; attrs; _ } -> (name, attrs, false) | Nli.NVal { name; attrs; _ } -> (name, attrs, true) in
          let k = nli ^ ":" ^ name in
          add_name acc [ "$items" ] k;
          let has p = List.exists p attrs in
          if has (function Nli.Shim _ -> true | _ -> false) then add_name acc [ "imports"; "shims" ] k;
          if has (function Nli.Target _ -> true | _ -> false) then add_name acc [ "imports"; "targets" ] k;
          if has (function Nli.Audit _ -> true | _ -> false) then add_name acc [ "imports"; "audited" ] k;
          if has (function Nli.Paid _ -> true | _ -> false) then add_name acc [ "imports"; "paid" ] k;
          if has (function Nli.Catch _ -> true | _ -> false) then add_name acc [ "imports"; "catch" ] k;
          if has (function Nli.Countable -> true | _ -> false) then add_name acc [ "imports"; "countable" ] k;
          if is_val && List.exists (contains (Env.nli_ml_name ~modpath:mp name attrs)) net_markers then
            add_name acc [ "network"; "shim_net_heuristic" ] k)
        i.iitems)
    f.imports;
  (* the uses of prelude and imported values *)
  List.iter
    (fun (e : expr) ->
      match e.e with
      | Var { nli = Some vi; _ } -> (
          let label () =
            match vi.origin with
            | `Import _ -> value_key vi.vpath
            | `Prelude | `User _ -> ( match Lint.nl_name e with Some n -> n | None -> vi.ml_name)
          in
          List.iter
            (function
              | Nli.Target s when s = "ocaml" || s = "melange" -> add_name acc [ "imports"; "target_bound"; s ] (label ())
              | _ -> ())
            vi.attrs;
          if List.mem vi.ml_name Lint.connect_targets then add_count acc [ "connections"; label () ] 1;
          match (vi.origin, query_kind e.ty) with
          | `Import _, Some (d, _) -> add_name acc [ "sql"; d; "generated" ] (label ())
          | _ -> ())
      | _ -> ())
    nodes;
  (* sql *)
  List.iter (fun (k, nls) -> add_count acc [ "sql"; "pg"; k ] (uses nls)) (pg_counts @ run_counts "Sql");
  List.iter (fun (k, nls) -> add_count acc [ "sql"; "mssql"; k ] (uses nls)) (mssql_counts @ run_counts "Mssql");
  (* the SQL trust as nl audit --sql lists it (sql-unchecked vals, links, global reads, bodiless contracts) *)
  List.iter (fun (k, _, t) -> add_name acc [ "trust"; "sql_items" ] (k ^ " " ^ t)) (Trust.sql_items f);
  fixed [ "network" ] network_keys;
  List.iter (fun (k, nls) -> add_count acc [ "network"; k ] (uses nls)) https_counts;
  fixed [ "secrets" ] secret_keys;
  fixed [ "state"; "makers" ] maker_keys;
  add_count acc [ "state"; "locks" ] (uses lock_keys);
  add_count acc [ "state"; "flights" ] (uses flight_keys);
  (* vals and tests, modules and functors included *)
  let decl_of = Lint.decl_of f in
  let top_vals = lazy (Sql_check.top_vals f) in
  let route_paths = Hashtbl.create 8 in
  let rec tops mp ts =
    List.iter
      (function
        | TVal { name; ty; body; _ } ->
            let k = key (dotted (mp @ [ name ])) in
            (match query_kind ty with
            | Some (d, `Read) -> add_name acc [ "sql"; d; "read_vals" ] k
            | Some (d, `Write) -> add_name acc [ "sql"; d; "write_vals" ] k
            | None -> ());
            if Lint.growing_container ~decl_of ty || type_mentions ~decl_of 0 ty then add_name acc [ "state"; "vals" ] k;
            (* a route: a val bound to a Route.make application, under any lets; its method when
               it is a constructor at the call or through a same-file val *)
            let rec value (e : expr) =
              match (Sql_check.unwrap e).e with Let (_, b) | LetQ { body = b; _ } -> value b | _ -> Sql_check.unwrap e
            in
            (match (value body).e with
            | App (h, m :: _) when Sql_check.prelude_ml (Sql_check.unwrap h) = Some Route_check.make_ml ->
                add_name acc [ "routes"; "names" ] k;
                Hashtbl.replace route_paths (mp @ [ name ]) k;
                Option.iter
                  (fun (_, mname) -> add_count acc [ "routes"; "methods"; mname ] 1)
                  (Route_check.method_of (Lazy.force top_vals) f Route_check.empty m)
            | _ -> ())
        | TTest _ -> add_count acc [ "tests"; "test" ] 1
        | TTestIo _ -> add_count acc [ "tests"; "test_io" ] 1
        | TProperty _ -> add_count acc [ "tests"; "property" ] 1
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> tops (mp @ [ name ]) body
        | _ -> ())
      ts
  in
  tops [] f.tops;
  (* per item holding SQL (a val, a fn; every literal of it at every depth, merged) its dialect, policy,
     reads, writes and check; per route the items its handler reaches *)
  let qkeys = Hashtbl.create 8 in
  let policy = Sql_policy.file_policy f in
  let unchecked = Sql_check.unchecked_items f in
  List.iter
    (fun (path, d, (lit : expr), (eff : Sql_effect.t)) ->
      let k = key (match path with [] -> "(test)" | _ -> dotted path) in
      Hashtbl.replace qkeys path k;
      let row fld v = add_name acc [ "sql"; "queries"; k; fld ] v in
      row "dialect" d;
      let escapes = match List.find_opt (fun (p, _, _) -> p = path) unchecked with Some (_, _, ks) -> List.map fst ks | None -> [] in
      (* what nl check enforces on it (nl scope runs no solver): a policy's proof, an escape, or nothing *)
      (* a literal that sql-queries built is scoped by construction: [built POLICY], and its case *)
      let built = match a.site lit.path with Some ("sql-queries", _) -> true | _ -> false in
      (match policy with
      | Some (p, _) when d = "mssql" && built ->
          row "policy" p.name;
          row "check" ("built " ^ p.name);
          (match List.rev path with
          | v :: _ when String.starts_with ~prefix:"by-" v ->
              row "principal" (match String.sub v 3 (String.length v - 3) with "staff" -> "staff-as" | c -> c)
          | _ -> ())
      | Some (p, _) when d = "mssql" ->
          row "policy" p.name;
          (* an escape of the shape only leaves the access proof standing, so both are listed *)
          if not (List.mem "access" escapes) then row "check" ("policy " ^ p.name);
          List.iter (fun k -> row "check" ("unchecked " ^ k)) escapes
      | _ -> row "check" "no-policy");
      List.iter (row "reads") (Sql_effect.read_lines eff);
      List.iter (row "writes") (Sql_effect.write_lines eff))
    (* one row per item: its literals' effects merged, its dialect the first literal's (a row lists each) *)
    (let effs = Sql_policy.effects f in
     let paths = List.sort_uniq compare (List.map (fun (p, _, _, _) -> p) effs) in
     List.concat_map
       (fun p ->
         let mine = List.filter (fun (p', _, _, _) -> p' = p) effs in
         List.sort_uniq compare (List.map (fun (_, d, _, _) -> d) mine)
         |> List.map (fun d ->
                let (_, _, lit, _) = List.find (fun (_, d', _, _) -> d' = d) mine in
                (p, d, lit, Sql_effect.merge (List.filter_map (fun (_, d', _, e) -> if d' = d then Some e else None) mine))))
       paths);
  let bodies = Hashtbl.create 32 in
  let rec reg mp ts =
    List.iter
      (function
        | TFn fs -> List.iter (fun (fn : fn) -> Hashtbl.replace bodies (mp @ [ fn.name ]) fn.body) fs
        | TVal { name; body; _ } -> Hashtbl.replace bodies (mp @ [ name ]) body
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> reg (mp @ [ name ]) body
        | _ -> ())
      ts
  in
  reg [] f.tops;
  (* what a handler reaches through same-file items; "opaque" where the walk cannot see on: a call through a
     local, a record field or any computed head, a value of another file (an imported .nli, a user value with no
     body here), a query whose text is no literal *)
  let reaches handler =
    let out = ref [] and seen = Hashtbl.create 8 in
    let rec go e =
      Infer.iter_expr
        (fun (x : expr) ->
          match x.e with
          | Var { def = Some p; _ } -> (
              (match Hashtbl.find_opt qkeys p with Some k -> out := k :: !out | None -> ());
              if not (Hashtbl.mem seen p) then (
                Hashtbl.add seen p ();
                match Hashtbl.find_opt bodies p with Some b -> go b | None -> if not (Hashtbl.mem qkeys p) then out := "opaque" :: !out))
          | Var { nli = Some { origin = `Import _; _ }; _ } -> out := "opaque" :: !out
          | App (h, args) -> (
              (match (Sql_check.unwrap h).e with
              | Var { def = None; nli = None; _ } -> out := "opaque" :: !out
              | Var _ | Lambda _ -> ()
              | _ -> out := "opaque" :: !out);
              match Sql_check.prelude_ml (Sql_check.unwrap h), args with
              | Some ml, text :: _ :: _ when Sql_check.query_ctor_ml ml -> (
                  match (Sql_check.unwrap text).e with Lit (Ast.LString _) -> () | _ -> out := "opaque" :: !out)
              | _ -> ())
          | _ -> ())
        e
    in
    go handler;
    !out
  in
  let routed = Hashtbl.create 8 in
  let route_add path k = add_name acc path k; if k <> "opaque" then Hashtbl.replace routed k () in
  List.iter
    (Infer.iter_expr (fun (x : expr) ->
         match x.e with
         | App (h, [ r; handler ]) when Sql_check.prelude_ml (Sql_check.unwrap h) = Some "Nl_rt_web.arm" ->
             (* an arm of a top-level route val under its key; any other arm (a route from a list, a parameter) under
                "(unlisted)", opaque *)
             let path, extra =
               match (Sql_check.unwrap r).e with
               | Var { def = Some p; _ } when Hashtbl.mem route_paths p -> ([ "sql"; "routes"; Hashtbl.find route_paths p ], [])
               | _ -> ([ "sql"; "routes"; "(unlisted)" ], [ "opaque" ])
             in
             if not (Hashtbl.mem acc.names path) then Hashtbl.replace acc.names path (Hashtbl.create 1);
             List.iter (route_add path) (extra @ reaches handler)
         | _ -> ()))
    (Sql_check.roots f);
  (* SQL never leaves the review surface: an item no route reaches is listed as unrouted *)
  Hashtbl.iter (fun _ k -> if not (Hashtbl.mem routed k) then add_name acc [ "sql"; "unrouted" ] k) qkeys;
  (* typestate *)
  List.iter (fun p -> Option.iter (add_name acc [ "typestate"; "once" ]) (type_key p)) f.once_types;
  let s = Consume_lint.summary f in
  List.iter (fun p -> Option.iter (add_name acc [ "typestate"; "tracked" ]) (type_key p)) s.tracked;
  let own =
    let l = ref [] in
    let rec go mp ts =
      List.iter
        (function
          | TFn fs -> List.iter (fun (fn : fn) -> l := dotted (mp @ [ fn.name ]) :: !l) fs
          | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) body
          | _ -> ())
        ts
    in
    go [] f.tops;
    !l
  in
  List.iter
    (fun t -> add_name acc [ "typestate"; "transitions" ] (if List.mem t own then key t else value_key (String.split_on_char '.' t)))
    s.transitions;
  (* allows: declarations, then record fields *)
  let allow site (n, r) =
    add_name acc [ "allows"; "names"; n ] (key site);
    add_name acc [ "allows"; "reasons" ] (Printf.sprintf "%s %s: %s" (key site) n r);
    add_count acc [ "allows"; "total" ] 1
  in
  List.iter (fun (d : lint_decl) -> List.iter (allow (dotted d.lname)) d.lallow) f.lint_decls;
  let rec core mp (ts : Ast.top list) =
    List.iter
      (fun (t : Ast.top) ->
        match t.t with
        | Type ds ->
            List.iter
              (fun (d : Ast.tydecl) ->
                let fields = match d.tdef with Record fs -> fs | Variant (_, inl) -> List.concat_map snd inl | Alias _ | Gadt _ -> [] in
                List.iter (fun (fl : Ast.field) -> List.iter (allow (dotted (mp @ [ d.tname.name; fl.fname.name ]))) (field_allows fl)) fields)
              ds
        | Module { name; body; _ } | Functor { name; body; _ } -> core (mp @ [ name.name ]) body
        | _ -> ())
      ts
  in
  core [] a.core;
  (* the (example ..) forms, from the core tree (an example is also a TTest; [tests.test] is the TTests
     that are not examples) *)
  add_count acc [ "tests"; "example" ] (Ast.example_count a.core);
  (* trust *)
  List.iter (fun (n, _, _, _) -> add_name acc [ "trust"; "partial_fns" ] (key n)) (Total.partials a.core);
  List.iter
    (fun (k, _, _, name, _) ->
      match k with
      | "raw" -> add_count acc [ "trust"; "provenance_items"; "Html.raw" ] 1
      | "unchecked" -> add_count acc [ "trust"; "provenance_items"; "Req.unchecked" ] 1
      | "reveal" -> add_count acc [ "trust"; "provenance_items"; "Secret.reveal" ] 1
      | "origin_of_config" -> add_count acc [ "trust"; "provenance_items"; "Https.origin-of-config?" ] 1
      | "get_url" -> add_count acc [ "trust"; "provenance_items"; "Https.get-url?" ] 1
      | _ -> add_name acc [ "trust"; "provenance_nli" ] (value_key (String.split_on_char '.' name)))
    (Trust.provenance_sites f)

(* ---------- the snapshot ---------- *)

let snapshot ~target (analyses : (string * Driver.analysis) list) : t =
  let seen = Hashtbl.create 8 in
  let files =
    List.sort (fun (a, _) (b, _) -> compare a b)
      (List.filter_map
         (fun (p, a) ->
           let p = normalise p in
           if Hashtbl.mem seen p then None else (Hashtbl.add seen p (); Some (p, a)))
         analyses)
  in
  let acc = { counts = Hashtbl.create 64; names = Hashtbl.create 64 } in
  let trust = ref Diag.no_trust and contracts = ref Contracts.zero in
  List.iter
    (fun (file, (a : Driver.analysis)) ->
      match a.tast with
      | None -> ()
      | Some f ->
          collect acc ~file a f;
          trust := Diag.add_trust !trust a.trust;
          contracts :=
            { Contracts.fns = !contracts.fns + a.contracts.fns; contracted = !contracts.contracted + a.contracts.contracted;
              refined_types = !contracts.refined_types + a.contracts.refined_types })
    files;
  let c p = Count (count acc p) and n p = Names (names acc p) in
  let fixed p keys = Obj (List.map (fun k -> (k, c (p @ [ k ]))) keys) in
  let dyn_counts p = Obj (List.filter_map (fun k -> match count acc (p @ [ k ]) with 0 -> None | m -> Some (k, Count m)) (keys_under acc.counts p)) in
  let dyn_names p = Obj (List.map (fun k -> (k, n (p @ [ k ]))) (keys_under acc.names p)) in
  let dialect d ks =
    Obj
      (List.map (fun k -> (k, c [ "sql"; d; k ])) ks
      @ List.map (fun k -> (k, n [ "sql"; d; k ])) [ "read_vals"; "write_vals" ]
      @ List.map (fun k -> (k, c [ "sql"; d; k ])) [ "exec"; "exec_count"; "fetch"; "transaction" ]
      @ [ ("generated", n [ "sql"; d; "generated" ]) ])
  in
  let queries =
    let p = [ "sql"; "queries" ] in
    let ks = List.sort_uniq compare (Hashtbl.fold (fun path _ l -> if List.length path = 4 && is_prefix p path then List.nth path 2 :: l else l) acc.names []) in
    let fields k = if names acc (p @ [ k; "principal" ]) = [] then query_fields else built_fields in
    Obj (List.map (fun k -> (k, Obj (List.map (fun fld -> (fld, n (p @ [ k; fld ]))) (fields k)))) ks)
  in
  let trust_fields =
    match Diag.trust_json !trust with `Assoc kvs -> List.map (function k, `Int i -> (k, Count i) | k, _ -> (k, Count 0)) kvs | _ -> []
  in
  let body =
    [ ( "imports",
        Obj
          [ ("modules", n [ "imports"; "modules" ]); ("items", Count (List.length (names acc [ "$items" ])));
            ("shims", n [ "imports"; "shims" ]); ("targets", n [ "imports"; "targets" ]); ("audited", n [ "imports"; "audited" ]);
            ("paid", n [ "imports"; "paid" ]); ("catch", n [ "imports"; "catch" ]);
            ("countable", n [ "imports"; "countable" ]);
            ("target_bound", Obj [ ("ocaml", n [ "imports"; "target_bound"; "ocaml" ]); ("melange", n [ "imports"; "target_bound"; "melange" ]) ]) ] );
      ( "sql",
        Obj
          [ ("pg", dialect "pg" [ "read"; "write" ]); ("mssql", dialect "mssql" [ "read"; "write"; "batch" ]); ("queries", queries);
            ("routes", dyn_names [ "sql"; "routes" ]); ("unrouted", n [ "sql"; "unrouted" ]) ] );
      ("connections", dyn_counts [ "connections" ]);
      ( "network",
        Obj
          ((match fixed [ "network" ] (network_keys @ https_keys) with Obj l -> l | _ -> [])
          @ [ ("shim_net_heuristic", n [ "network"; "shim_net_heuristic" ]) ]) );
      ("routes", Obj [ ("names", n [ "routes"; "names" ]); ("methods", fixed [ "routes"; "methods" ] route_methods) ]);
      ("secrets", fixed [ "secrets" ] secret_keys);
      ( "state",
        Obj
          [ ("vals", n [ "state"; "vals" ]); ("makers", fixed [ "state"; "makers" ] maker_keys); ("locks", c [ "state"; "locks" ]);
            ("flights", c [ "state"; "flights" ]) ] );
      ( "typestate",
        Obj [ ("once", n [ "typestate"; "once" ]); ("tracked", n [ "typestate"; "tracked" ]); ("transitions", n [ "typestate"; "transitions" ]) ] );
      ("allows", Obj [ ("names", dyn_names [ "allows"; "names" ]); ("reasons", n [ "allows"; "reasons" ]); ("total", c [ "allows"; "total" ]) ]);
      ( "trust",
        Obj
          (trust_fields
          @ [ ("partial_fns", n [ "trust"; "partial_fns" ]); ("provenance_items", dyn_counts [ "trust"; "provenance_items" ]);
              ("provenance_nli", n [ "trust"; "provenance_nli" ]); ("sql_items", n [ "trust"; "sql_items" ]) ]) );
      ( "tests",
        Obj
          [ ("test", Count (count acc [ "tests"; "test" ] - count acc [ "tests"; "example" ])); ("test_io", c [ "tests"; "test_io" ]);
            ("property", c [ "tests"; "property" ]); ("example", c [ "tests"; "example" ]);
            ("fns", Count !contracts.fns); ("contracted", Count !contracts.contracted); ("refined_types", Count !contracts.refined_types) ] ) ]
  in
  { files = List.map fst files; target; untyped = List.filter_map (fun (p, (a : Driver.analysis)) -> if a.tast = None then Some p else None) files; body }

let files t = t.files
let body t = t.body
let untyped t = t.untyped
let target t = t.target

(* ---------- JSON ---------- *)

let strings l = `List (List.map (fun s -> `String s) l)

let rec node_json = function Count n -> `Int n | Names l -> strings l | Obj kvs -> `Assoc (List.map (fun (k, v) -> (k, node_json v)) kvs)

let to_json t : Yojson.Safe.t =
  `Assoc
    ([ ("scope", `Int 1); ("files", strings t.files); ("target", `String (Target.to_string t.target)); ("untyped", strings t.untyped) ]
    @ List.map (fun (k, v) -> (k, node_json v)) t.body)

let to_string_json t = Yojson.Safe.to_string (to_json t)

let not_snapshot = "not an nl scope snapshot (scope 1)"

(* the dynamic-key objects and the kind of their leaves; every other object has fixed keys *)
let dynamic =
  [ ([ "connections" ], `Count); ([ "allows"; "names" ], `Names); ([ "trust"; "provenance_items" ], `Count); ([ "sql"; "queries" ], `Rows);
    ([ "sql"; "routes" ], `Names) ]

(* a row of [sql.queries]: an object of these name lists *)
let row_skel = Obj (List.map (fun k -> (k, Names [])) built_fields)

(* the trust keys the summary writes only when non-zero (Diag.trust_json), right after [provenance] in this
   order; an absent one reads as 0. A policy program under nl scope (no refinement) counts its covered literals
   in [sql_skipped] *)
let trust_optional = [ "paid"; "nli_catch"; "sql_unchecked"; "sql_hand"; "sql_built_unproved"; "sql_skipped" ]

(* every subset of [l], each in [l]'s order *)
let rec subsets = function [] -> [ [] ] | x :: r -> let s = subsets r in s @ List.map (fun t -> x :: t) s

let after_provenance extra ks = List.concat_map (fun k -> if k = "provenance" then k :: extra else [ k ]) ks

(* the full key order of the fixed object at [path], every optional key present ({!diff} merges in it) *)
let schema_keys path (skel : (string * node) list) =
  let ks = List.map fst skel in
  if path = [ "trust" ] then after_provenance trust_optional ks else ks

let fixed_keys path (skel : (string * node) list) =
  let ks = List.map fst skel in
  if path = [ "trust" ] then List.map (fun extra -> after_provenance extra ks) (subsets trust_optional)
  else if path = [ "sql"; "queries"; "*" ] then [ ks; List.filter (fun k -> k <> "principal") ks ]
  else [ ks ]

let rec strictly_sorted = function a :: (b :: _ as r) -> compare a b < 0 && strictly_sorted r | _ -> true

(* [n] has the shape of the empty snapshot [skel] at [path]: the same node kind at every
   fixed path, fixed objects with exactly the schema's keys in its order, dynamic objects with
   distinct sorted keys holding only counts (or only name lists); every name list, [files] and
   [untyped] strictly sorted, so distinct *)
let rec conforms path (skel : node) (n : node) =
  match (skel, n) with
  | Count _, Count _ -> true
  | Names _, Names l -> strictly_sorted l
  | Obj sk, Obj kvs -> (
      match List.assoc_opt path dynamic with
      | Some kind ->
          strictly_sorted (List.map fst kvs)
          && List.for_all (fun (_, v) -> match (kind, v) with `Count, Count _ -> true | `Names, Names l -> strictly_sorted l | `Rows, (Obj _ as o) -> conforms (path @ [ "*" ]) row_skel o | _ -> false) kvs
      | None ->
          List.mem (List.map fst kvs) (fixed_keys path sk)
          && List.for_all
               (fun (k, v) -> match List.assoc_opt k sk with Some s -> conforms (path @ [ k ]) s v | None -> (match v with Count _ -> true | _ -> false))
               kvs)
  | _ -> false

let of_json ?target (j : Yojson.Safe.t) : (t, string) result =
  let ( let* ) = Result.bind in
  let str_list = function
    | `List l -> List.fold_right (fun x acc -> match (x, acc) with `String s, Ok l -> Ok (s :: l) | _ -> Error not_snapshot) l (Ok [])
    | _ -> Error not_snapshot
  in
  let rec node = function
    | `Int n -> Ok (Count n)
    | `List _ as l -> Result.map (fun l -> Names l) (str_list l)
    | `Assoc kvs ->
        Result.map (fun l -> Obj l)
          (List.fold_right (fun (k, v) acc -> let* l = acc in let* v = node v in Ok ((k, v) :: l)) kvs (Ok []))
    | _ -> Error not_snapshot
  in
  match j with
  | `Assoc (("scope", `Int 1) :: ("files", files) :: ("target", `String tg) :: ("untyped", untyped) :: rest) -> (
      let sorted l = if strictly_sorted l then Ok l else Error not_snapshot in
      let* files = Result.bind (str_list files) sorted in
      let* untyped = Result.bind (str_list untyped) sorted in
      (* every untyped FILE is one of [files], as [snapshot] builds it *)
      let* () = if List.for_all (fun u -> List.mem u files) untyped then Ok () else Error not_snapshot in
      let* body = List.fold_right (fun (k, v) acc -> let* l = acc in let* v = node v in Ok ((k, v) :: l)) rest (Ok []) in
      match Target.of_string tg with
      | None -> Error not_snapshot
      | Some tgt -> (
          if not (conforms [] (Obj (snapshot ~target:tgt []).body) (Obj body)) then Error not_snapshot
          else
            match target with
            | Some want when want <> tgt -> Error ("was taken for target " ^ tg)
            | _ -> Ok { files; target = tgt; untyped; body }))
  | _ -> Error not_snapshot

(* ---------- text ---------- *)

let to_text t =
  let b = Buffer.create 1024 in
  let line s = Buffer.add_string b s; Buffer.add_char b '\n' in
  if t.untyped <> [] then line ("untyped: " ^ String.concat ", " t.untyped);
  line ("files:" ^ (if t.files = [] then "" else " " ^ String.concat ", " t.files));
  line ("target: " ^ Target.to_string t.target);
  let rec go pre = function
    | Count 0 | Names [] -> ()
    | Count n -> line (Printf.sprintf "%s: %d" pre n)
    | Names l -> List.iter (fun s -> line (pre ^ " " ^ s)) l
    | Obj kvs -> List.iter (fun (k, v) -> go (pre ^ "." ^ k) v) kvs
  in
  List.iter (fun (k, v) -> go k v) t.body;
  Buffer.contents b

(* ---------- the delta ---------- *)

type change = Counted of int * int | Listed of string list * string list | Nested of (string * change) list

type d = { base_files : string list; now_files : string list; untyped_base : string list; untyped_now : string list; changes : (string * change) list }

(* one path of both trees; an absent key reads as 0 / [] / {}, its kind from the other side; [skel] the empty
   snapshot at [path] *)
let rec diff ~(skel : node option) path (b : node option) (c : node option) : change option =
  match (match b with Some x -> x | None -> Option.get c) with
  | Count _ ->
      let v = function Some (Count n) -> n | _ -> 0 in
      if v b = v c then None else Some (Counted (v b, v c))
  | Names _ ->
      let v = function Some (Names l) -> l | _ -> [] in
      let minus x y = List.filter (fun s -> not (List.mem s y)) x in
      let added = minus (v c) (v b) and removed = minus (v b) (v c) in
      if added = [] && removed = [] then None else Some (Listed (added, removed))
  | Obj _ ->
      let v = function Some (Obj l) -> l | _ -> [] in
      let kb = List.map fst (v b) and kc = List.map fst (v c) in
      (* a dynamic object's keys sorted; a fixed object's both key lists merged in schema order (a base
         with [trust.paid] and a current with [trust.nli_catch] report both) *)
      let keys =
        if List.mem_assoc path dynamic then List.sort_uniq compare (kb @ kc)
        else
          let schema = match skel with Some (Obj sk) -> schema_keys path sk | _ -> [] in
          let union = kb @ List.filter (fun k -> not (List.mem k kb)) kc in
          List.filter (fun k -> List.mem k union) schema
      in
      let sk = match skel with Some (Obj l) -> l | _ -> [] in
      let children =
        List.filter_map
          (fun k -> Option.map (fun ch -> (k, ch)) (diff ~skel:(if List.assoc_opt path dynamic = Some `Rows then Some row_skel else List.assoc_opt k sk) (path @ [ k ]) (List.assoc_opt k (v b)) (List.assoc_opt k (v c))))
          keys
      in
      if children = [] then None else Some (Nested children)

let delta ~(base : t) (now : t) : d =
  { base_files = base.files; now_files = now.files; untyped_base = base.untyped; untyped_now = now.untyped;
    changes =
      (match diff ~skel:(Some (Obj (snapshot ~target:now.target []).body)) [] (Some (Obj base.body)) (Some (Obj now.body)) with
      | Some (Nested l) -> l
      | _ -> []) }

let rec change_json = function
  | Counted (b, a) -> `Assoc [ ("before", `Int b); ("after", `Int a) ]
  | Listed (a, r) -> `Assoc [ ("added", strings a); ("removed", strings r) ]
  | Nested kvs -> `Assoc (List.map (fun (k, v) -> (k, change_json v)) kvs)

let delta_to_json (d : d) : Yojson.Safe.t =
  `Assoc
    ([ ("scope_delta", `Int 1); ("base_files", strings d.base_files); ("files", strings d.now_files);
       ("untyped", `Assoc [ ("base", strings d.untyped_base); ("now", strings d.untyped_now) ]) ]
    @ List.map (fun (k, v) -> (k, change_json v)) d.changes)

let delta_to_string_json d = Yojson.Safe.to_string (delta_to_json d)

let delta_to_text (d : d) =
  let b = Buffer.create 256 in
  let line s = Buffer.add_string b s; Buffer.add_char b '\n' in
  let list k l = line (k ^ ":" ^ if l = [] then "" else " " ^ String.concat ", " l) in
  if d.untyped_now <> [] then list "untyped" d.untyped_now;
  if d.untyped_base <> [] then list "untyped.base" d.untyped_base;
  list "base_files" d.base_files;
  list "files" d.now_files;
  let rec go pre = function
    | Counted (x, y) -> line (Printf.sprintf "  %s %d -> %d" pre x y)
    | Listed (a, r) -> List.iter (fun s -> line ("+ " ^ pre ^ " " ^ s)) a; List.iter (fun s -> line ("- " ^ pre ^ " " ^ s)) r
    | Nested kvs -> List.iter (fun (k, v) -> go (pre ^ "." ^ k) v) kvs
  in
  List.iter (fun (k, v) -> go k v) d.changes;
  Buffer.contents b

(* ---------- nl scope ---------- *)

let run (opts : Driver.opts) ~base files =
  let t0 = Unix.gettimeofday () in
  let target = opts.target in
  (* the base first: a usage error before any analysis; read through Source, so the serve memo traces it *)
  let base =
    Option.map
      (fun path ->
        let src = Driver.read_bytes path in
        match Yojson.Safe.from_string src with
        | exception Yojson.Json_error _ -> Tools.usage "%s: %s" path not_snapshot
        | j -> (
            match of_json ~target j with
            | Ok t -> t
            | Error m when m = not_snapshot -> Tools.usage "%s: %s" path m
            | Error m -> Tools.usage "--base %s %s" path m))
      base
  in
  (* a FILE spelled twice (lexically) is analysed once, so its diagnostics print once; each is
     analysed under its normalised path, so diagnostics spell it as the snapshot does and the
     order of the FILE arguments never reaches the output *)
  let files =
    let seen = Hashtbl.create 8 in
    List.filter_map (fun f -> let p = normalise f in if Hashtbl.mem seen p then None else (Hashtbl.add seen p (); Some p)) files
  in
  let analyses = List.map (fun file -> (file, Driver.analyse ~target ~file (Driver.read_bytes file))) files in
  let snap = snapshot ~target analyses in
  let json, text =
    match base with
    | None -> (to_json snap, fun () -> to_text snap)
    | Some base ->
        let d = delta ~base snap in
        (delta_to_json d, fun () -> delta_to_text d)
  in
  if untyped snap = [] then (
    (match opts.format with Json -> Out.print_endline (Yojson.Safe.to_string json) | Text -> Out.print_string (text ()));
    0)
  else
    (* the error diagnostics as [nl check] prints them, the line, the summary; the exit code
       as [nl check]'s (10 §2: 4 for expand/limit), floored to 1 so exit 0 always means complete *)
    let diags = List.filter Diag.is_error (List.concat_map (fun (_, (a : Driver.analysis)) -> a.diags) analyses) in
    let trust = List.fold_left (fun t (_, (a : Driver.analysis)) -> Diag.add_trust t a.trust) Diag.no_trust analyses in
    let contracts = List.fold_left (fun c (_, (a : Driver.analysis)) -> Contracts.add c a.contracts) Contracts.zero analyses in
    let result, result_text = match opts.format with Json -> (Some json, None) | Text -> (None, Some (text ())) in
    Driver.print_diags ?result ?result_text ~trust ~contracts opts diags
      ~elapsed_ms:(int_of_float ((Unix.gettimeofday () -. t0) *. 1000.));
    match Driver.exit_code diags opts with 0 -> 1 | n -> n
