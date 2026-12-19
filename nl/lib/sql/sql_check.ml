(* The static query pass: every application of [Sql.read-query] / [Sql.write-query]
   in a typed file. The text must be a string literal (read here by the compiler's copy of the lexer,
   [Sql_text]); the params function must take a record of the file or of an imported .nli, or unit;
   the placeholders and the record's wire names must agree; a read text has no write keyword. Errors
   only, phase [sql]; it reads [Tast] and never rewrites it. *)

open Tast

let read_ml = "Nl_rt.Sql.read_query"
let write_ml = "Nl_rt.Sql.write_query"

(* the MSSQL constructors, checked by the T-SQL twin of the lexer *)
let mssql_ctors = [ ("Nl_rt.Sql.mssql_read_query", `Read); ("Nl_rt.Sql.mssql_write_query", `Write); ("Nl_rt.Sql.mssql_batch_query", `Batch);
    (* the read batch, judged by Sql_text.tsql_read_batch *)
    ("Nl_rt.Sql.mssql_read_batch_query", `Read_batch);
    (* the flat read, the same walk with ~many:true *)
    ("Nl_rt.Sql.mssql_read_flat_query", `Read_flat) ]

(* a prelude Sql value: every Sql item is shimmed into the runtime's [Nl_rt.Sql] or [Nl_rt_sql]; an Mssql one into
   [Nl_rt.Sql] or [Nl_rt_mssql] *)
let is_sql_ml ml =
  String.starts_with ~prefix:"Nl_rt.Sql." ml || String.starts_with ~prefix:"Nl_rt_sql." ml || String.starts_with ~prefix:"Nl_rt_mssql." ml

let prelude_ml (e : expr) = match e.e with Var { nli = Some { origin = `Prelude; ml_name; _ }; _ } -> Some ml_name | _ -> None

(* [s] cut to at most [n] bytes, on a UTF-8 boundary, with an ellipsis *)
let clip n s =
  if String.length s <= n then s
  else
    let k = ref (max 0 (n - 3)) in
    while !k > 0 && Char.code s.[!k] land 0xC0 = 0x80 do decr k done;
    String.sub s 0 !k ^ "\xe2\x80\xa6"

exception Found

(* every root expression of the file: fn bodies and contracts, vals, tests, properties, module and
   functor bodies, and every fn parameter default [(?x : T = d)], which the
   emitted fn evaluates as [?(x = d)] (target_check.ml walks them the same way) *)
let roots (f : file) =
  let rec defaults acc tops =
    List.fold_left
      (fun acc t ->
        match t with
        | TFn fs ->
            List.fold_left
              (fun acc (fn : fn) -> List.fold_left (fun acc l -> match l with POptional (_, Some d) -> d :: acc | _ -> acc) acc fn.labels)
              acc fs
        | TModule { body; _ } | TFunctor { body; _ } -> defaults acc body
        | _ -> acc)
      acc tops
  in
  List.map (fun (_, e, _) -> e) (Lint.roots f) @ List.rev (defaults [] f.tops)

let mentions (f : file) =
  try
    List.iter
      (Infer.iter_expr (fun e -> match prelude_ml e with Some ml when is_sql_ml ml -> raise Found | _ -> ()))
      (roots f);
    false
  with Found -> true

(* ---------- the records a query may take ---------- *)

let key_of (fl : Ast.field) =
  List.find_map
    (fun (a : Sexp.t) ->
      match a.node with
      | List (Paren, [ k; { node = Atom (String, raw); _ } ]) when Sexp.ident_name k = Some "key" -> Sexp.string_value raw
      | _ -> None)
    fl.fattrs

(* (field name, wire name) of a record: the wire name is the (key "..") or the field name *)
let wire (fs : Ast.field list) = List.map (fun (fl : Ast.field) -> (fl.fname.name, Option.value (key_of fl) ~default:fl.fname.name)) fs

(* the record types of the file (module bodies included) and of its imports, by path *)
let records (f : file) : (Ty.path * (string * string) list) list =
  let rec local mp tops =
    List.concat_map
      (function
        | TType ds ->
            List.filter_map
              (fun (d : Ast.tydecl) -> match d.tdef with Record fs -> Some ({ Ty.modpath = mp; name = d.tname.name }, wire fs) | _ -> None)
              ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> local (mp @ [ name ]) body
        | _ -> [])
      tops
  in
  let imported (i : import) =
    let mp = String.split_on_char '.' i.imodule in
    List.filter_map
      (function
        | Nli.NType { name; def = Some (Ast.Record fs); _ } ->
            let m, n = Lint.split_item mp name in
            Some ({ Ty.modpath = m; name = n }, wire fs)
        | _ -> None)
      i.iitems
  in
  local [] f.tops @ List.concat_map imported f.imports

(* ---------- one application ---------- *)

let rec unwrap (e : expr) = match e.e with Coerce (x, _) | Unsafe (x, _) -> unwrap x | _ -> e

let diag code (e : expr) msg = Diag.make ~code ~span:e.loc ~path:e.path msg

let non_literal (e : expr) =
  diag "sql/non-literal" e "the query text must be a string literal: `Sql.read-query`/`write-query` read it at compile time"

(* the placeholders [names] against the record's wire names (both dialects) *)
let params_rules ~(fields : (string * string) list option) ~tname (lit : expr) names acc =
  match fields with
  | None -> acc
  | Some fields ->
      let acc =
        List.fold_left
          (fun acc n ->
            if List.exists (fun (_, w) -> w = n) fields then acc
            else diag "sql/param-missing" lit (Printf.sprintf "`@%s` is not a field of `%s`" (clip 60 n) (clip 60 tname)) :: acc)
          acc names
      in
      List.fold_left
        (fun acc (fname, w) ->
          if List.mem w names then acc
          else
            diag "sql/param-unreferenced" lit
              (Printf.sprintf "field `%s` of `%s` is not a `@%s` in the query" (clip 36 fname) (clip 36 tname) (clip 36 w))
            :: acc)
        acc fields

let check_text ~read ~(fields : (string * string) list option) ~tname (lit : expr) s acc =
  if String.trim s = "" then diag "sql/empty-text" lit "the query text is empty" :: acc
  else
    let _, names = Sql_text.rewrite s in
    let acc =
      match Sql_text.first_positional s with
      | Some p -> diag "sql/bad-placeholder" lit (Printf.sprintf "`%s` is positional: nl binds by name, write `@name`" (clip 20 p)) :: acc
      | None -> acc
    in
    (* an @name right after an operator character: the lexer ends the operator there, so [a <@b] is [<]
       then a placeholder, not the [<@] operator *)
    let acc =
      match List.find_opt (fun (_, i, _) -> i > 0 && Sql_text.op_char s.[i - 1]) (Sql_text.placeholders s) with
      | Some (p, i, _) ->
          let k = ref (i - 1) in
          while !k > 0 && Sql_text.op_char s.[!k - 1] do decr k done;
          diag "sql/bad-placeholder" lit
            (Printf.sprintf "`%s` glues an operator to `@%s`: put a space between the operator and @%s" (clip 24 (String.sub s !k (i - !k + 1 + String.length p)))
               (clip 30 p) (clip 30 p))
          :: acc
      | None -> acc
    in
    (* a read is an allow-list of statement heads ([Sql_text.read_head]); the message names the
       write keyword when there is one, else the head *)
    let acc =
      if (not read) || Sql_text.read_head s then acc
      else
        match Sql_text.write_keyword s with
        | Some k ->
            diag "sql/mode-mismatch" lit (Printf.sprintf "`%s` in a read query: use `Sql.write-query`, or remove the write" (clip 20 k)) :: acc
        | None ->
            let head = match Sql_text.tokens s with Sql_text.Word w :: _ -> w | _ -> "the text" in
            let msg =
              if List.mem head [ "select"; "with"; "values"; "table"; "show"; "explain" ] then
                Printf.sprintf "this `%s` is not a read (an into, an explain analyze or a second statement); a read is select/values/table/show/explain or a with ending in one" head
              else Printf.sprintf "`%s` is not a read statement; a read is select/values/table/show/explain or a with ending in one" (clip 20 head)
            in
            diag "sql/mode-mismatch" lit msg :: acc
    in
    params_rules ~fields ~tname lit names acc

(* a constructor applied to fewer than all its arguments: the rest would arrive at a call this pass
   does not see, so the params rules could not run *)
let partial (h : expr) ~read =
  diag "sql/non-literal" h
    (if read then "apply `Sql.read-query` to its text, params and rows in one call"
     else "apply `Sql.write-query` to its text, params, rows and conflicts in one call")

(* the parameter record of a params argument (both dialects): [None] when the type is refused (reported) *)
let param_record records (params : expr) acc =
  match Ty.repr params.ty with
  | Ty.TArrow (_, p, _) -> (
      match Ty.repr p with
      | Ty.TCon ({ modpath = []; name = "unit" }, []) -> (Some [], "unit", acc)
      | Ty.TCon (path, _) when List.mem_assoc path records -> (Some (List.assoc path records), Ty.path_to_string path, acc)
      | t ->
          ( None,
            "",
            diag "sql/params-not-record" params
              (Printf.sprintf "`%s` is not a record type: a query's parameters are a record of the file (or `Sql.no-params`)"
                 (clip 60 (Ty.to_string t)))
            :: acc ))
  | _ ->
      (* unreachable: the application typed, so the argument has the type [(Sql.params p)], an arrow *)
      (None, "", acc)

let check_app records ~read (h : expr) (args : expr list) acc =
  match args with
  | _ when List.length args < if read then 3 else 4 -> partial h ~read :: acc
  | text :: params :: _ ->
      let fields, tname, acc = param_record records params acc in
      (match (unwrap text).e with
      | Lit (Ast.LString s) -> check_text ~read ~fields ~tname (unwrap text) s acc
      | _ -> non_literal text :: acc)
  | _ -> acc

(* ---------- exec-count ---------- *)

let exec_count_ml = "Nl_rt_sql.exec_count"

(* the twin, keyed on its ml name (the val is defined in the IO half, Nl_rt_mssql) *)
let mssql_exec_count_ml = "Nl_rt_mssql.exec_count"

(* the top-level [val]s of the file, module bodies included, by path *)
let top_vals (f : file) =
  let rec go mp acc tops =
    List.fold_left
      (fun acc t ->
        match t with
        | TVal { name; body; _ } -> (mp @ [ name ], body) :: acc
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> go (mp @ [ name ]) acc body
        | _ -> acc)
      acc tops
  in
  List.rev (go [] [] f.tops)

(* the body of the same-file top-level val [d] names *)
let lookup vals (f : file) d =
  match List.assoc_opt d vals with
  | Some b -> Some b
  | None -> ( match d with m :: r when m = f.module_name -> List.assoc_opt r vals | _ -> None)

(* the literal text of a query expression, when it is visible: an inline constructor application ([ctors]; by default
   [Sql.write-query]) with a literal text, or a [Var] naming a same-file top-level val whose body is one (followed a
   few steps); [None] for a parameter or anything else *)
let visible_text ?(ctors = [ write_ml ]) vals (f : file) (q : expr) =
  let rec go depth (q : expr) =
    let q = unwrap q in
    match q.e with
    | App (h, text :: _) when (match prelude_ml (unwrap h) with Some ml -> List.mem ml ctors | None -> false) -> (
        match (unwrap text).e with Lit (Ast.LString s) -> Some s | _ -> None)
    | Var { def = Some d; nli = None; _ } when depth > 0 -> Option.bind (lookup vals f d) (go (depth - 1))
    | _ -> None
  in
  go 3 q

(* ---------- the MSSQL constructors ---------- *)

let mssql_name = function `Read -> "read-query" | `Write -> "write-query" | `Batch -> "batch-query" | `Read_batch -> "read-batch-query" | `Read_flat -> "read-flat-query"

let mssql_non_literal (e : expr) =
  diag "sql/non-literal" e "the query text must be a string literal: `Mssql.read-query`/`read-batch-query`/`read-flat-query`/`write-query`/`batch-query` read it at compile time"

let mssql_partial (h : expr) kind =
  diag "sql/non-literal" h
    (match kind with
    | (`Read | `Read_batch | `Read_flat) as k -> Printf.sprintf "apply `Mssql.%s` to its text, params, types and rows in one call" (mssql_name k)
    | k -> Printf.sprintf "apply `Mssql.%s` to its text, params, types, rows and conflicts in one call" (mssql_name k))

(* a name the positional rewrite owns: p1, P2, ... (T-SQL names compare case-insensitively) *)
let positional_name n =
  let n = String.lowercase_ascii n in
  String.length n > 1 && n.[0] = 'p' && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub n 1 (String.length n - 1))

(* outside a string literal a T-SQL text is printable ASCII, TAB, LF and CRLF. A lone CR (SQL
   Server may end a `--` comment there, the lexers do not), a control character or a byte >= 0x80 (names SQL Server
   folds by its collation, not by ASCII case) would let the compiler's lexer and the server read different
   statements: the read/write judgement and the placeholders below rest on it *)
let tsql_bad_byte s =
  let n = String.length s in
  let strs = List.filter_map (fun (t : Sql_parse.token) -> match t.tok with Sql_parse.Str _ -> Some t.span | _ -> None) (Sql_parse.lex Sql_parse.Mssql s) in
  let ok i = let c = s.[i] in (c >= ' ' && c <= '~') || c = '\t' || c = '\n' || (c = '\r' && i + 1 < n && s.[i + 1] = '\n') in
  let rec go i = if i >= n then None else if ok i || List.exists (fun (a, b) -> a <= i && i < b) strs then go (i + 1) else Some i in
  go 0

let check_text_mssql kind ~fields ~tname (lit : expr) s acc =
  if String.trim s = "" then diag "sql/empty-text" lit "the query text is empty" :: acc
  else
    match tsql_bad_byte s with
    | Some i ->
        diag "sql/unsupported-feature" lit
          (Printf.sprintf "byte 0x%02x at offset %d: outside a string literal a T-SQL text is printable ASCII, TAB, LF and CRLF" (Char.code s.[i]) i)
        :: acc
    | None ->
    let _, names = Sql_text.tsql_rewrite s in
    let acc =
      match List.find_opt positional_name (names @ Sql_text.tsql_locals s) with
      | Some p ->
          diag "sql/bad-placeholder" lit (Printf.sprintf "`@%s` is reserved for the positional rewrite (@p1, @p2, ...): rename it" (clip 30 p)) :: acc
      | None -> acc
    in
    let mismatch is use = Printf.sprintf "`%s` needs %s; this is a %s: use `Mssql.%s`" (mssql_name kind) (if kind = `Read then "one select" else "one insert/update/delete/merge") is use in
    let acc =
      match (Sql_text.tsql_kind s, kind) with
      | `Refused r, _ -> diag "sql/unsupported-feature" lit r :: acc
      | `Ddl, _ ->
          diag "sql/unsupported-feature" lit "DDL (create, alter, drop, truncate, grant, revoke, deny, select ... into) is refused in a query: migrations are `nl-sql migrate` (11 §6)" :: acc
      | `Write, `Read -> diag "sql/mode-mismatch" lit (mismatch "write" "write-query") :: acc
      | (`Read | `Write | `Batch), `Read_batch -> (
          match Sql_text.tsql_read_batch ~many:false s with Some r -> diag "sql/mode-mismatch" lit r :: acc | None -> acc)
      | (`Read | `Write | `Batch), `Read_flat -> (
          match Sql_text.tsql_read_batch ~many:true s with Some r -> diag "sql/mode-mismatch" lit r :: acc | None -> acc)
      | `Batch, (`Read | `Write) -> diag "sql/mode-mismatch" lit (mismatch "batch" "batch-query") :: acc
      | `Read, `Write -> diag "sql/mode-mismatch" lit (mismatch "read" "read-query") :: acc
      | _ -> acc
    in
    params_rules ~fields ~tname lit names acc

(* [Sql.Unsupported]: the constructor of the prelude type [Sql.sqltype] *)
let is_unsupported (x : expr) ml =
  ml = "Unsupported" && match Ty.repr x.ty with Ty.TCon ({ modpath = [ "Sql" ]; name = "sqltype" }, _) -> true | _ -> false

(* the [Unsupported "name"] constructors of a ptypes argument, with the name: in the expression itself, or in the
   same-file top-level vals it names (followed a few steps) *)
let unsupported_types vals (f : file) (e : expr) =
  let found = ref [] in
  let rec go depth (e : expr) =
    Infer.iter_expr
      (fun (x : expr) ->
        match x.e with
        | Ctor { ml; args = [ a ]; _ } when is_unsupported x ml -> (
            match (unwrap a).e with Lit (Ast.LString s) -> found := (s, x) :: !found | _ -> ())
        | Var { def = Some d; nli = None; _ } when depth > 0 -> Option.iter (go (depth - 1)) (lookup vals f d)
        | _ -> ())
      e
  in
  go 3 e;
  List.rev !found

(* the sqltype list a query passes, read as written: a list literal whose every element is
   (tuple "NAME" TYPE), inline or the body of the same-file top-level val its resolved definition path names
   (followed a few steps); [Error why] for anything else (an element whose name is no literal, a call, a splice, a
   computed list). The runtime binds each placeholder to the FIRST entry of its exact name in this same list *)
let ptypes_literal vals (e : expr) =
  let rec go depth (e : expr) =
    let e = unwrap e in
    match e.e with
    | Tast.List els ->
        let item x = match (unwrap x).e with Tuple [ k; t ] -> (match (unwrap k).e with Lit (Ast.LString n) -> Some (n, t) | _ -> None) | _ -> None in
        let items = List.map item els in
        if List.mem None items then Error "an element is not (tuple \"NAME\" TYPE) with a literal name" else Ok (List.filter_map Fun.id items)
    | Var { def = Some d; nli = None; _ } when depth > 0 -> (
        match List.assoc_opt d vals with Some b -> go (depth - 1) b | None -> Error "it names no top-level val of this file")
    | _ -> Error "it is not a list literal or a top-level val of this file holding one"
  in
  go 3 e

(* the runtime matches names case-exactly (tsql_rewrite numbers @gid and @GID apart, and
   [Nl_rt_mssql.params] looks each name up exactly in the encoder's list and the sqltype list), while the policy
   checker folds ASCII case. So no two spellings equal ignoring case meet in one query: not two placeholders, not two
   record keys, not two sqltype names; and a placeholder spells its record key and its sqltype name exactly *)
let case_rules ~(fields : (string * string) list option) ~(keys : string list option) (lit : expr) names acc =
  let lc = String.lowercase_ascii in
  let twice what l =
    let rec go = function [] -> None | x :: r -> ( match List.find_opt (fun y -> lc y = lc x) r with Some y -> Some (x, y) | None -> go r) in
    Option.map
      (fun (x, y) ->
        if x = y then Printf.sprintf "%s `%s` twice: the runtime binds the first" what (clip 40 x)
        else Printf.sprintf "%s `%s` and `%s` differ only in case: the runtime keeps them apart, the policy checker does not" what (clip 40 x) (clip 40 y))
      (go l)
  in
  let near what l =
    List.find_map
      (fun n -> match List.find_opt (fun k -> k <> n && lc k = lc n) l with Some k when not (List.mem n l) -> Some (Printf.sprintf "`@%s` is spelled `%s` in the %s: the runtime matches names exactly" (clip 40 n) (clip 40 k) what) | _ -> None)
      names
  in
  let wires = Option.map (List.map snd) fields in
  List.fold_left
    (fun acc m -> match m with Some m -> diag "sql/param-case" lit m :: acc | None -> acc)
    acc
    [ twice "placeholders" (List.map (fun n -> "@" ^ n) names); Option.bind wires (twice "the params record keys"); Option.bind keys (twice "the sqltype list names");
      Option.bind wires (near "params record"); Option.bind keys (near "sqltype list") ]

let check_app_mssql records vals (f : file) kind (h : expr) (args : expr list) acc =
  match args with
  | _ when List.length args < if kind = `Read || kind = `Read_batch || kind = `Read_flat then 4 else 5 -> mssql_partial h kind :: acc
  | text :: params :: ptypes :: _ ->
      let fields, tname, acc = param_record records params acc in
      let acc =
        List.fold_left
          (fun acc (s, x) ->
            diag "sql/unsupported-type" x
              (Printf.sprintf "`%s` has no SQL Server parameter type (`Sql.Unsupported`): change the field's type or give its sqltype by hand" (clip 40 s))
            :: acc)
          acc (unsupported_types vals f ptypes)
      in
      (match (unwrap text).e with
      | Lit (Ast.LString s) ->
          let acc = check_text_mssql kind ~fields ~tname (unwrap text) s acc in
          if tsql_bad_byte s <> None then acc
          else
            let keys = match ptypes_literal vals ptypes with Ok l -> Some (List.map fst l) | Error _ -> None in
            case_rules ~fields ~keys (unwrap text) (snd (Sql_text.tsql_rewrite s)) acc
      | _ -> mssql_non_literal text :: acc)
  | _ -> acc

let check_file (f : file) : Diag.t list =
  let records = records f in
  let acc = ref [] in
  (* the callee nodes of the applications seen: a constructor met anywhere else (passed as a value)
     has no literal text at hand, so it is [sql/non-literal] *)
  let heads = ref [] in
  let ctor e = match prelude_ml e with Some ml when ml = read_ml -> Some true | Some ml when ml = write_ml -> Some false | _ -> None in
  let mssql_ctor e = Option.bind (prelude_ml e) (fun ml -> List.assoc_opt ml mssql_ctors) in
  let vals = lazy (top_vals f) in
  let visit (e : expr) =
    match e.e with
    | App (h, _ :: q :: _) when prelude_ml (unwrap h) = Some exec_count_ml ->
        (match visible_text (Lazy.force vals) f q with
        | Some s when not (Sql_text.counted s) ->
            acc := diag "sql/no-count" e "`exec-count` needs a bare insert/update/delete/merge; this statement's tag carries no row count" :: !acc
        | _ -> ())
    | App (h, _ :: q :: _) when prelude_ml (unwrap h) = Some mssql_exec_count_ml ->
        (match visible_text ~ctors:[ "Nl_rt.Sql.mssql_write_query"; "Nl_rt.Sql.mssql_batch_query" ] (Lazy.force vals) f q with
        | Some s when not (Sql_text.tsql_counted s) ->
            acc := diag "sql/no-count" e "`exec-count` needs one insert/update/delete/merge with no output clause; a batch or an output has no row count" :: !acc
        | _ -> ())
    | App (h, args) -> (
        match ctor (unwrap h) with
        | Some read ->
            heads := unwrap h :: !heads;
            acc := check_app records ~read (unwrap h) args !acc
        | None -> (
            match mssql_ctor (unwrap h) with
            | Some kind ->
                heads := unwrap h :: !heads;
                acc := check_app_mssql records (Lazy.force vals) f kind (unwrap h) args !acc
            | None -> ()))
    | Var _ when ctor e <> None && not (List.memq e !heads) -> acc := non_literal e :: !acc
    | Var _ when mssql_ctor e <> None && not (List.memq e !heads) -> acc := mssql_non_literal e :: !acc
    | _ -> ()
  in
  List.iter (Infer.iter_expr visit) (roots f);
  (* every check finds a query constructor by its resolved prelude identity; bound to a functor's
     parameter, Sql's or Mssql's constructors would be reached as the parameter's values, which no check resolves.
     The argument is the written path: a prelude root module cannot be shadowed at the root, and a nested module
     of that name is refused too (conservative) *)
  let rec apps tops =
    List.iter
      (function
        | TModuleApp { arg = ap, an; site = span, path; _ } when List.mem (List.hd (ap @ [ an ])) [ "Sql"; "Mssql" ] ->
            acc :=
              Diag.make ~code:"sql/non-literal" ~span ~path
                (Printf.sprintf "`%s` as a functor argument: its query constructors would be reached through the parameter, where no text is checked" (String.concat "." (ap @ [ an ])))
              :: !acc
        | TModule { body; _ } | TFunctor { body; _ } -> apps body
        | _ -> ())
      tops
  in
  apps f.tops;
  Diag.sort !acc

(* ---------- the imported policies' types, the (sql-unchecked ..) vals ---------- *)

(* a query constructor's OCaml name: the pg twins and every Mssql query constructor, by the shim's naming
   (Nl_rt.Sql.mssql_<kind>_query), so any constructor of that naming is covered *)
let query_ctor_ml ml =
  ml = read_ml || ml = write_ml
  || (String.starts_with ~prefix:"Nl_rt.Sql.mssql_" ml && String.ends_with ~suffix:"_query" ml)

let rec unchecked_vals mp (tops : top list) =
  List.concat_map
    (function
      | TVal { name; body; unchecked; _ } when unchecked <> [] -> [ (mp @ [ name ], body, unchecked) ]
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> unchecked_vals (mp @ [ name ]) body
      | _ -> [])
    tops

let unchecked_items (f : file) = unchecked_vals [] f.tops

let is_query_val body =
  match (unwrap body).e with App (h, _) -> ( match prelude_ml (unwrap h) with Some ml -> query_ctor_ml ml | None -> false) | _ -> false

(* the query constructor applications of an expression, at any depth (arguments, lets, closures) *)
let query_apps (body : expr) =
  let n = ref 0 in
  Infer.iter_expr (fun (e : expr) -> match e.e with App (h, _) when (match prelude_ml (unwrap h) with Some ml -> query_ctor_ml ml | None -> false) -> incr n | _ -> ()) body;
  !n

(* what one (sql-unchecked ..) escapes: the val's own constructor application and its text literal *)
let escaped_nodes (body : expr) =
  let b = unwrap body in
  match b.e with App (_, text :: _) when is_query_val body -> [ body; b; unwrap text ] | _ -> []

(* a staff/principal TYPE names a type of the importing program: one the file declares (module path included)
   or one of its imports' type items; else sql/policy-shape at the clause *)
let type_known (f : file) written =
  let parts = String.split_on_char '.' written in
  let modpath, name = match List.rev parts with n :: rm -> (List.rev rm, n) | [] -> ([], written) in
  List.exists (fun (d : typedef) -> d.dpath.Ty.modpath = modpath && d.dpath.name = name) f.typedefs
  || List.exists
       (fun (i : import) ->
         let im = String.split_on_char '.' i.imodule in
         List.exists (function Nli.NType { name = n; _ } -> im @ String.split_on_char '.' n = parts | Nli.NVal _ -> false) i.iitems)
       f.imports

let policy_items (f : file) =
  let types =
    List.concat_map
      (fun (i : import) ->
        List.concat_map
          (fun p ->
            List.filter_map
              (fun (ty, (c : Sql_policy_item.clause)) ->
                if type_known f ty then None
                else
                  Some
                    (Diag.make ~code:"sql/policy-shape" ~span:c.cspan ~path:c.cpath
                       ~fixes:[ { Diag.title = "declare the type in the importing file, or name one it declares"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                       (clip 160 (Printf.sprintf "`%s` names no type of %s; the policy's TYPE is one of the importing program" ty f.module_name))))
              (Sql_policy_item.type_names p))
          i.ipolicies)
      f.imports
  in
  (* the snapshot is loaded and every policy name resolved against it (fail closed) *)
  let snaps =
    List.concat_map
      (fun (i : import) ->
        List.concat_map
          (fun p -> match Sql_policy_item.load p with Error d -> [ d ] | Ok sc -> Sql_policy_item.validate p sc)
          i.ipolicies)
      f.imports
  in
  let vals =
    List.filter_map
      (fun (path, (body : expr), ks) ->
        let kinds = List.map fst ks in
        let dup = List.find_opt (fun k -> List.length (List.filter (( = ) k) kinds) > 1) kinds in
        if not (is_query_val body) then
          Some
            (Diag.make ~code:"sql/unchecked-reason" ~span:body.loc ~path:body.path
               ~fixes:[ { Diag.title = "put (sql-unchecked ..) on a val bound to an Sql or Mssql query constructor"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
               (clip 160 (Printf.sprintf "`%s`: sql-unchecked goes on a top-level val bound to a query constructor" (String.concat "." path))))
        else if query_apps body > 1 then
          (* an escape covers exactly one query literal *)
          Some
            (Diag.make ~code:"sql/unchecked-reason" ~span:body.loc ~path:body.path
               ~fixes:[ { Diag.title = "bind each query to a val of its own, escaped or checked"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
               (clip 160 (Printf.sprintf "`%s`: sql-unchecked covers one query; this val's body builds %d" (String.concat "." path) (query_apps body))))
        else
          (* one (sql-unchecked KIND ..) per kind and val *)
          Option.map
            (fun k ->
              Diag.make ~code:"sql/unchecked-reason" ~span:body.loc ~path:body.path
                ~fixes:[ { Diag.title = "keep one (sql-unchecked " ^ k ^ " ..) with one reason"; applicability = Hint; kind = None; cls = Local; edits = [] } ]
                (clip 160 (Printf.sprintf "`%s`: (sql-unchecked %s ..) twice on one val" (String.concat "." path) k)))
            dup)
      (unchecked_items f)
  in
  Diag.sort (types @ snaps @ vals)

(* the record types of the file and its imports with each field's written type: (field, wire
   name, type as written, e.g. "Staff.email"); the principal-type check compares the last against the policy's TYPE *)
let written_ty (t : Ast.ty) = match t with Ast.TName (mp, n, _) -> String.concat "." (mp @ [ n ]) | _ -> ""

let record_fields (f : file) : (Ty.path * (string * string * string) list) list =
  let typed fs = List.map (fun (fl : Ast.field) -> (fl.fname.name, Option.value (key_of fl) ~default:fl.fname.name, written_ty fl.fty)) fs in
  let rec local mp tops =
    List.concat_map
      (function
        | TType ds -> List.filter_map (fun (d : Ast.tydecl) -> match d.tdef with Record fs -> Some ({ Ty.modpath = mp; name = d.tname.name }, typed fs) | _ -> None) ds
        | TModule { name; body; _ } | TFunctor { name; body; _ } -> local (mp @ [ name ]) body
        | _ -> [])
      tops
  in
  let imported (i : import) =
    let mp = String.split_on_char '.' i.imodule in
    List.filter_map
      (function
        | Nli.NType { name; def = Some (Ast.Record fs); _ } -> let m, n = Lint.split_item mp name in Some ({ Ty.modpath = m; name = n }, typed fs)
        | _ -> None)
      i.iitems
  in
  local [] f.tops @ List.concat_map imported f.imports
