(* nl-sql describe: each query file prepared (unnamed) on the server and described, then its parameter and column
   types, column nullability (outer joins aside) and (for a write with a target table) the target's unique constraints
   read from the catalog; one JSON document on stdout for nl sql-gen. All five connection options are required and
   passed to pgx every time (pgx reads PG* from the environment for any it is not given); the password comes from the
   one variable --password-env names. --dry-run prints what would be sent and never connects. --dialect mssql
   describes T-SQL files through nl_rt.mssql instead: per file
   sp_describe_undeclared_parameters, sp_describe_first_result_set and the target's unique constraints and indexes;
   the JSON says "dialect": "mssql" and gives each type's precision, scale and maxlen. It never reads MSSQL_* or PG*. *)

open Cmdliner

let q_types = "select oid::int8, typname::text from pg_catalog.pg_type where oid = any ($1::oid[])"

let q_notnull =
  "select a.attrelid::int8, a.attnum::int4, a.attnotnull, c.relname::text from pg_catalog.pg_attribute a join pg_catalog.pg_class c on c.oid = a.attrelid where (a.attrelid, a.attnum) in (select u.r, u.n from unnest ($1::oid[], $2::int2[]) as u (r, n))"

(* the target's constraints (p, u, x) and its plain unique indexes (a 23505 names the index), each with its
   kind (one vocabulary for both dialects: pk, unique, exclusion) and its key columns in order, joined by
   chr(31) (a unit separator no identifier holds in practice, so a [,] in a name cannot split); an expression
   key is [expr]. The anti-join counts only p/u/x constraints (an FK's conindid names the referenced table's
   index, which must not hide it); only the key columns (k.o <= indnkeyatts), never an INCLUDE column *)
let q_constraints =
  String.concat " "
    [ "select c.conname::text, case c.contype when 'p' then 'pk' when 'u' then 'unique' else 'exclusion' end,";
      "coalesce((select string_agg(coalesce(a.attname::text, 'expr'), chr(31) order by k.o)";
      "from unnest(c.conkey) with ordinality as k(n, o)";
      "left join pg_catalog.pg_attribute a on a.attrelid = c.conrelid and a.attnum = k.n and k.n > 0), '')";
      "from pg_catalog.pg_constraint c where c.conrelid = to_regclass($1::text) and c.contype in ('p', 'u', 'x')";
      "union all";
      "select i.relname::text, 'unique',";
      "coalesce((select string_agg(coalesce(a.attname::text, 'expr'), chr(31) order by k.o)";
      "from unnest(x.indkey::int2[]) with ordinality as k(n, o)";
      "left join pg_catalog.pg_attribute a on a.attrelid = x.indrelid and a.attnum = k.n and k.n > 0";
      "where k.o <= x.indnkeyatts), '')";
      "from pg_catalog.pg_index x join pg_catalog.pg_class i on i.oid = x.indexrelid";
      "where x.indrelid = to_regclass($1::text) and x.indisunique";
      "and not exists (select 1 from pg_catalog.pg_constraint c where c.conindid = x.indexrelid and c.contype in ('p', 'u', 'x'))";
      "order by 1" ]

(* one describe [conflicts] entry: {name, kind, columns}; the column-list parsers are Nl.Sql_describe_text's *)
let pg_columns = Nl.Sql_describe_text.pg_columns

let conflict_json name kind columns =
  `Assoc [ ("name", `String name); ("kind", `String kind); ("columns", `List (List.map (fun c -> `String c) columns)) ]

type file_info = {
  file : string;
  name : string;
  text : string;
  rewritten : string;
  names : string list;
  write : bool;
  target : string option;
}

(* [Error msg]: the text is neither a read nor a write, reported as sql/describe-failed *)
let info ~root file =
  let text = In_channel.with_open_bin file In_channel.input_all in
  let rewritten, names = Nl.Sql_text.rewrite text in
  let fi write target = Ok { file; name = Nl.Sql_gen.name_of_file (Nl.Sql_gen.relative ~root file); text; rewritten; names; write; target } in
  match Nl.Sql_text.statement text with
  | `Read -> fi false None
  | `Write t -> fi true t
  | `Other -> Error (file, Nl.Sql_gen.neither_msg)

let mode fi = if fi.write then "write" else "read"

let dry_run fi =
  Printf.printf "-- %s (name %s, %s%s)\n%s\n" fi.file fi.name (mode fi)
    (match fi.target with Some t -> ", target " ^ t | None -> "")
    fi.rewritten;
  Printf.printf "-- parameters: %s\n" (String.concat ", " (List.mapi (fun i n -> Printf.sprintf "$%d %s" (i + 1) n) fi.names));
  Printf.printf "-- catalog:\n%s;\n%s;\n%s;%s\n" q_types q_notnull q_constraints
    (match fi.target with Some t when fi.write -> "  -- $1 = " ^ t | _ -> "  -- not run: no write target")

let failed file msg =
  let d = Nl.Diag.make ~code:"sql/describe-failed" ~span:{ Nl.Loc.dummy with file } ~path:[] (Printf.sprintf "%s: %s" file msg) in
  prerr_endline (Nl.Diag.to_text d)

let now () =
  let t = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec

module P = Pgx_unix.Prepared

let cell = Pgx.Value.to_string

(* an oid is unsigned 32-bit; pgx keeps it in an int32 *)
let oid_of_string s = Int32.of_string ("0u" ^ s)
let oid_text o = Printf.sprintf "%lu" o
let array l = "{" ^ String.concat "," l ^ "}"
let str s = `String s

(* one file's JSON entry; a server error is [Error message] *)
let describe_one conn fi : (Yojson.Safe.t, string) result =
  match
    let s = P.prepare ~name:"" conn ~query:fi.rewritten in
    let d = Fun.protect ~finally:(fun () -> P.close s) (fun () -> P.describe s) in
    d
  with
  | exception Pgx.PostgreSQL_Error (_, r) -> Error (r.code ^ ": " ^ r.message)
  | poids, desc ->
      if List.length poids <> List.length fi.names then Error "the server's parameter count differs from the placeholders"
      else
        let fields = Option.value desc ~default:[] in
        let oids = List.sort_uniq compare (poids @ List.map (fun (f : Pgx.Result_desc.t) -> f.field_type) fields) in
        let typnames =
          if oids = [] then []
          else
            List.filter_map
              (function [ o; n ] -> (match (cell o, cell n) with Some o, Some n -> Some (oid_of_string o, n) | _ -> None) | _ -> None)
              (Pgx_unix.execute ~params:[ Pgx.Value.of_string (array (List.map oid_text oids)) ] conn q_types)
        in
        let typname o = match List.assoc_opt o typnames with Some n -> n | None -> "oid:" ^ oid_text o in
        let cols = List.filter_map (fun (f : Pgx.Result_desc.t) -> match (f.table, f.column) with Some t, Some c when c > 0 -> Some (t, c) | _ -> None) fields in
        let notnull =
          if cols = [] then []
          else
            List.filter_map
              (function
                | [ r; n; b; rel ] -> (
                    match (cell r, cell n, cell b) with
                    | Some r, Some n, Some b -> Some ((oid_of_string r, int_of_string n), (b = "t" || b = "true", cell rel))
                    | _ -> None)
                | _ -> None)
              (Pgx_unix.execute
                 ~params:
                   [ Pgx.Value.of_string (array (List.map (fun (t, _) -> oid_text t) cols));
                     Pgx.Value.of_string (array (List.map (fun (_, c) -> string_of_int c) cols)) ]
                 conn q_notnull)
        in
        let conflicts =
          match fi.target with
          | Some t when fi.write ->
              List.filter_map
                (function
                  | [ n; k; cols ] -> (
                      match (cell n, cell k) with
                      | Some n, Some k -> Some (conflict_json n k (pg_columns (Option.value (cell cols) ~default:"")))
                      | _ -> None)
                  | _ -> None)
                (Pgx_unix.execute ~params:[ Pgx.Value.of_string t ] conn q_constraints)
          | _ -> []
        in
        let source (f : Pgx.Result_desc.t) =
          match (f.table, f.column) with Some t, Some c -> Option.value (List.assoc_opt (t, c) notnull) ~default:(false, None) | _ -> (false, None)
        in
        (* an outer join can null a NOT NULL column *)
        let nns, made = Nl.Sql_gen.outer_join_nullable fi.text (List.map (fun (f : Pgx.Result_desc.t) -> let nn, rel = source f in (f.name, rel, nn)) fields) in
        if made <> [] then prerr_endline (Nl.Diag.to_text (Nl.Sql_gen.outer_join_warning ~file:fi.file made));
        let column (f : Pgx.Result_desc.t) nn =
          `Assoc
            [ ("name", str f.name); ("typname", str (typname f.field_type)); ("notnull", `Bool nn);
              ("modifier", `Int (Int32.to_int f.modifier)) ]
        in
        Ok
          (`Assoc
            [ ("file", str fi.file); ("name", str fi.name); ("text", str fi.text); ("mode", str (mode fi));
              ("target", match fi.target with Some t when fi.write -> str t | _ -> `Null);
              ("params", `List (List.map2 (fun n o -> `Assoc [ ("name", str n); ("typname", str (typname o)) ]) fi.names poids));
              ("columns", match desc with None -> `Null | Some _ -> `List (List.map2 column fields nns));
              ("conflicts", `List conflicts);
              ("outer_join_nullable", `List (List.map str made)) ])

let describe host port user database password_env root dry files =
  match List.map (info ~root) files with
  | exception Sys_error m -> Printf.eprintf "nl-sql: %s\n" m; 2
  | all -> (
      let infos = List.filter_map Result.to_option all in
      let neither = List.filter_map (function Error e -> Some e | Ok _ -> None) all in
      List.iter (fun (file, m) -> failed file m) neither;
      let rc code = if code = 0 && neither <> [] then 1 else code in
      if dry then (List.iter dry_run infos; rc 0)
      else
      rc
      @@
      match Sys.getenv_opt password_env with
      | None -> Printf.eprintf "nl-sql: --password-env %s: the variable is not set\n" password_env; 2
      | Some password -> (
          match Pgx_unix.connect ~ssl:`No ~host ~port ~user ~password ~database ~verbose:0 () with
          | exception Pgx.PostgreSQL_Error (_, r) -> failed (Printf.sprintf "%s:%d/%s" host port database) (r.code ^ ": " ^ r.message); 1
          | exception e -> failed (Printf.sprintf "%s:%d/%s" host port database) (Printexc.to_string e); 1
          | conn ->
              let finally () = try Pgx_unix.close conn with _ -> () in
              Fun.protect ~finally (fun () ->
                  let rec go acc ok = function
                    | [] -> (List.rev acc, ok)
                    | fi :: rest -> (
                        match describe_one conn fi with
                        | Ok j -> go (j :: acc) ok rest
                        | Error m -> failed fi.file m; go acc false rest
                        | exception e -> failed fi.file (Printexc.to_string e); go acc false rest)
                  in
                  let qs, ok = go [] true infos in
                  let doc = `Assoc [ ("describe_at", str (now ())); ("database", str database); ("queries", `List qs) ] in
                  print_endline (Yojson.Safe.pretty_to_string doc);
                  if ok then 0 else 1)))

(* ---- --dialect mssql ---- *)

(* a T-SQL N'...' literal: quotes doubled *)
let nlit s = "N'" ^ String.concat "''" (String.split_on_char '\'' s) ^ "'"

let q_undeclared tsql = "exec sp_describe_undeclared_parameters @tsql = " ^ nlit tsql

let q_first_result_set tsql params =
  Printf.sprintf "exec sp_describe_first_result_set @tsql = %s, @params = %s, @browse_information_mode = 1" (nlit tsql) (nlit params)

(* the unique constraints (PK, UQ) and unique indexes of the write targets: a 2627 names the first, a 2601 the second;
   each with its kind (pk, unique; never exclusion) and its key columns in order,
   each quotename'd and concatenated ([a]][b][c]: no separator, so no name can split, and no control character, which
   FOR XML ... TYPE refuses); the index arm leaves out the indexes backing a PK or UQ (no duplicate rows) *)
let q_conflicts targets =
  let ids = String.concat ", " (List.map (fun t -> "object_id(" ^ nlit t ^ ")") targets) in
  let cols obj idx =
    Printf.sprintf
      "(select quotename(c.name) from sys.index_columns ic join sys.columns c on c.object_id = ic.object_id and c.column_id = ic.column_id where ic.object_id = %s and ic.index_id = %s and ic.is_included_column = 0 order by ic.key_ordinal for xml path(''), type).value('.', 'nvarchar(max)')"
      obj idx
  in
  Printf.sprintf
    "select k.name as name, case k.type when 'PK' then 'pk' else 'unique' end as kind, %s as columns from sys.key_constraints k where k.parent_object_id in (%s) and k.type in ('PK', 'UQ') union all select i.name as name, 'unique' as kind, %s as columns from sys.indexes i where i.object_id in (%s) and i.is_unique = 1 and i.is_primary_key = 0 and i.is_unique_constraint = 0 and i.name is not null order by name"
    (cols "k.parent_object_id" "k.unique_index_id") ids (cols "i.object_id" "i.index_id") ids

(* the names of a concatenation of quotename'd identifiers: [x]] y][z] is ["x] y"; "z"] *)
let bracketed = Nl.Sql_describe_text.bracketed

type mfile = {
  mfile : string;
  mname : string;
  mtext : string;
  wire : string;  (* the positional @pN rewrite the runtime sends *)
  pnames : string list;  (* in @p1.. order *)
  kind : [ `Read | `Write | `Batch | `Read_batch ];  (* a batch tsql_read_batch accepts *)
  targets : string list;
}

(* [Error msg]: DDL or a refused feature, reported as sql/describe-failed *)
let minfo ~root file =
  let text = In_channel.with_open_bin file In_channel.input_all in
  let wire, pnames = Nl.Sql_text.tsql_rewrite text in
  let fi kind = Ok { mfile = file; mname = Nl.Sql_gen.name_of_file (Nl.Sql_gen.relative ~root file); mtext = text; wire; pnames; kind; targets = (if kind = `Read || kind = `Read_batch then [] else Nl.Sql_gen.tsql_targets text) } in
  match Nl.Sql_text.tsql_kind text with
  | `Read -> fi `Read
  | `Write -> fi `Write
  | `Batch -> if Nl.Sql_text.tsql_read_batch ~many:false text = None then fi `Read_batch else fi `Batch
  | `Ddl -> Error (file, "DDL is no query (create, alter, drop, truncate, grant, revoke, deny, select ... into): migrations are `nl-sql migrate` (11 §6)")
  | `Refused r -> Error (file, r)

let mmode fi = match fi.kind with `Read -> "read" | `Write -> "write" | `Batch -> "batch" | `Read_batch -> "read-batch"

let mdry_run fi =
  Printf.printf "-- %s (name %s, %s%s)\n" fi.mfile fi.mname (mmode fi)
    (match fi.targets with [] -> "" | ts -> ", target " ^ String.concat ", " ts);
  print_endline (q_undeclared fi.wire);
  print_endline (q_first_result_set fi.wire "<from sp_describe_undeclared_parameters>");
  Printf.printf "-- parameters: %s\n" (String.concat ", " (List.mapi (fun i n -> Printf.sprintf "@p%d %s" (i + 1) n) fi.pnames));
  print_endline (match fi.targets with [] -> "-- catalog: not run: no write target" | ts -> "-- catalog:\n" ^ q_conflicts ts)

let col row k = match List.assoc_opt k row with Some (Some v) -> Some v | _ -> None
let truthy = function Some ("1" | "true" | "t") -> true | _ -> false

let size_fields (base, (z : Nl.Sql_gen.size)) =
  [ ("typname", str base); ("precision", `Int z.precision); ("scale", `Int z.scale); ("maxlen", `Int z.maxlen) ]

(* one file's JSON entry over a live session; a server error is [Error message]. The unit and cram tests do not reach
   it: it needs a server. *)
let mdescribe_one conn fi : (Yojson.Safe.t, string) result =
  let ( let* ) = Result.bind in
  let rows q = Result.map_error (function Nl_rt.Sql.Query (n, m) -> n ^ ": " ^ m | Connection m -> m | Decode _ -> "a describe row did not decode") (Nl_rt_mssql.describe_rows conn q) in
  let* prow = rows (q_undeclared fi.wire) in
  (* each row is keyed by its [name] column (@pN, the wire placeholder), never by position *)
  let strip n = String.lowercase_ascii (if String.starts_with ~prefix:"@" n then String.sub n 1 (String.length n - 1) else n) in
  let row_name r = Option.map strip (col r "name") in
  let wire_names = List.mapi (fun i _ -> "p" ^ string_of_int (i + 1)) fi.pnames in
  let* () =
    match List.find_opt (fun r -> match row_name r with Some n -> not (List.mem n wire_names) | None -> true) prow with
    | Some r -> Error (Printf.sprintf "the server described a parameter %s that is no placeholder" (Option.value (col r "name") ~default:"without a name"))
    | None -> Ok ()
  in
  let* ptypes =
    List.fold_right
      (fun (w, n) acc ->
        let* l = acc in
        match List.filter (fun r -> row_name r = Some w) prow with
        | [ r ] -> Ok (Option.value (col r "suggested_system_type_name") ~default:"sql_variant" :: l)
        | [] -> Error (Printf.sprintf "the server did not describe the parameter @%s (@%s)" n w)
        | _ -> Error (Printf.sprintf "the server described the parameter @%s (@%s) more than once" n w))
      (List.combine wire_names fi.pnames) (Ok [])
  in
  let decl = String.concat "," (List.mapi (fun i t -> Printf.sprintf "@p%d %s" (i + 1) t) ptypes) in
  let* crow = rows (q_first_result_set fi.wire decl) in
  (* browse mode 1 adds the hidden key columns; they are not the query's *)
  let crow = List.filter (fun r -> not (truthy (col r "is_hidden"))) crow in
  let* () =
    match List.find_opt (fun r -> Option.value (col r "name") ~default:"" = "") crow with
    | Some r ->
        Error
          (Printf.sprintf "result column %s has no name: name it with `as`"
             (Option.value (col r "column_ordinal") ~default:"?"))
    | None -> Ok ()
  in
  let* conflicts =
    match fi.targets with
    | [] -> Ok []
    | ts ->
        Result.map
          (List.filter_map (fun r ->
               match (col r "name", col r "kind") with
               | Some n, Some k -> Some (conflict_json n k (bracketed (Option.value (col r "columns") ~default:"")))
               | _ -> None))
          (rows (q_conflicts ts))
  in
  let column r =
    `Assoc
      ([ ("name", str (Option.value (col r "name") ~default:"")) ]
      @ (match size_fields (Nl.Sql_gen.system_type (Option.value (col r "system_type_name") ~default:"sql_variant")) with
        | t :: rest -> t :: ("notnull", `Bool (not (truthy (col r "is_nullable")))) :: rest
        | [] -> []))
  in
  Ok
    (`Assoc
      [ ("file", str fi.mfile); ("name", str fi.mname); ("text", str fi.mtext); ("mode", str (mmode fi));
        ("target", match fi.targets with [] -> `Null | ts -> str (String.concat ", " ts));
        ("params", `List (List.map2 (fun n t -> `Assoc (("name", str n) :: size_fields (Nl.Sql_gen.system_type t))) fi.pnames ptypes));
        ("columns", if crow = [] then `Null else `List (List.map column crow));
        ("conflicts", `List conflicts) ])

let tls_of = function "off" -> Ok Nl_rt_mssql.Off | "login-only" -> Ok Login_only | "required" -> Ok Required | t -> Error t

let trust_of = function
  | "ca-bundle" -> Ok Nl_rt_mssql.Ca_bundle
  | "trust-any" -> Ok Trust_any
  | t when String.starts_with ~prefix:"fingerprint:" t -> Ok (Fingerprint (String.sub t 12 (String.length t - 12)))
  | t -> Error t

let mdescribe host port user database password_env root dry tls trust files =
  match List.map (minfo ~root) files with
  | exception Sys_error m -> Printf.eprintf "nl-sql: %s\n" m; 2
  | all -> (
      let infos = List.filter_map Result.to_option all in
      let refused = List.filter_map (function Error e -> Some e | Ok _ -> None) all in
      List.iter (fun (file, m) -> failed file m) refused;
      let rc code = if code = 0 && refused <> [] then 1 else code in
      match (tls_of tls, Option.map trust_of trust) with
      | Error t, _ -> Printf.eprintf "nl-sql: --tls %s: expected off, login-only or required\n" t; 2
      | _, Some (Error t) -> Printf.eprintf "nl-sql: --trust %s: expected ca-bundle, fingerprint:sha256:<hex> or trust-any\n" t; 2
      | _ when dry -> List.iter mdry_run infos; rc 0
      | Ok tls, None when tls <> Nl_rt_mssql.Off ->
          Printf.eprintf "nl-sql: --tls %s needs --trust (ca-bundle, fingerprint:sha256:<hex> or trust-any)\n" (match tls with Login_only -> "login-only" | _ -> "required");
          2
      | Ok tls, trust -> (
          let trust = match trust with Some (Ok t) -> t | _ -> Nl_rt_mssql.Trust_any (* ignored under --tls off *) in
          rc
          @@
          match Sys.getenv_opt password_env with
          | None -> Printf.eprintf "nl-sql: --password-env %s: the variable is not set\n" password_env; 2
          | Some password ->
              let config = Nl_rt_mssql.make_config ~host ~port ~user ~password ~database ~tls ~trust in
              Eio_main.run @@ fun env ->
              Eio.Switch.run @@ fun sw ->
              (match Nl_rt_mssql.connect sw (Eio.Stdenv.net env :> Nl_rt_eio.net) (Eio.Stdenv.clock env :> Nl_rt_eio.clock) config with
              | Error e ->
                  failed (Printf.sprintf "%s:%d/%s" host port database)
                    (match e with Connection m -> m | Query (n, m) -> n ^ ": " ^ m | Decode _ -> "decode");
                  1
              | Ok conn ->
                  Fun.protect ~finally:(fun () -> Nl_rt_mssql.close conn) (fun () ->
                      let rec go acc ok = function
                        | [] -> (List.rev acc, ok)
                        | fi :: rest -> (
                            match mdescribe_one conn fi with
                            | Ok j -> go (j :: acc) ok rest
                            | Error m -> failed fi.mfile m; go acc false rest
                            | exception (Eio.Cancel.Cancelled _ as e) -> raise e
                            | exception e -> failed fi.mfile (Printexc.to_string e); go acc false rest)
                      in
                      let qs, ok = go [] true infos in
                      let doc = `Assoc [ ("dialect", str "mssql"); ("describe_at", str (now ())); ("database", str database); ("queries", `List qs) ] in
                      print_endline (Yojson.Safe.pretty_to_string doc);
                      if ok then 0 else 1))))

(* --dialect picks the path: pg (the default) describes against Postgres, mssql against SQL Server *)
let run dialect host port user database password_env root dry tls trust files =
  match dialect with
  | `Pg -> describe host port user database password_env root dry files
  | `Mssql -> mdescribe host port user database password_env root dry tls trust files

let describe_cmd =
  let req c n docv doc = Arg.(required & opt (some c) None & info [ n ] ~docv ~doc) in
  Cmd.v
    (Cmd.info "describe" ~doc:"Describe query files on a Postgres or SQL Server server, as JSON for nl sql-gen.")
    Term.(
      const run
      $ Arg.(value & opt (enum [ ("pg", `Pg); ("mssql", `Mssql) ]) `Pg & info [ "dialect" ] ~docv:"DIALECT" ~doc:"pg (the default) or mssql.")
      $ req Arg.string "host" "HOST" "Server host name or address (TCP only)."
      $ req Arg.int "port" "PORT" "Server port."
      $ req Arg.string "user" "USER" "User name."
      $ req Arg.string "database" "DB" "Database name."
      $ req Arg.string "password-env" "VAR" "The environment variable that holds the password (never the password itself)."
      $ Arg.(value & opt (some string) None & info [ "root" ] ~docv:"DIR" ~doc:"Query names are taken from the file paths relative to DIR.")
      $ Arg.(value & flag & info [ "dry-run" ] ~doc:"Print each rewritten text and the catalog queries; do not connect.")
      $ Arg.(value & opt string "required" & info [ "tls" ] ~docv:"MODE" ~doc:"mssql: off, login-only or required (the default).")
      $ Arg.(value & opt (some string) None & info [ "trust" ] ~docv:"TRUST"
               ~doc:"mssql: the server certificate check, ca-bundle, fingerprint:sha256:<hex> or trust-any; needed unless --tls off.")
      $ Arg.(non_empty & pos_all string [] & info [] ~docv:"FILE.sql"))

(* ---- nl-sql schema ----

   Catalog reads only (Nl.Sql_schema.catalog_texts), over the same connection, TLS and trust rules as describe;
   prints the snapshot JSON (Nl.Sql_schema.to_string) on stdout. --dry-run prints the texts and never connects.
   --dialect pg is refused (not supported). Exit 0 ok, 1 failed, 2 usage. *)

let schema_run dialect host port user database password_env dry tls trust =
  let texts = Nl.Sql_schema.catalog_texts "mssql" in
  match dialect with
  | `Pg -> prerr_endline "nl-sql schema: --dialect pg is not supported"; 2
  | `Mssql when dry -> List.iter (fun (n, t) -> Printf.printf "-- %s\n%s\n" n t) texts; 0
  | `Mssql -> (
      let need n = function Some v -> Ok v | None -> Error n in
      match (need "--host" host, need "--port" port, need "--user" user, need "--database" database, need "--password-env" password_env) with
      | Error n, _, _, _, _ | _, Error n, _, _, _ | _, _, Error n, _, _ | _, _, _, Error n, _ | _, _, _, _, Error n ->
          Printf.eprintf "nl-sql schema: %s is required unless --dry-run\n" n; 2
      | Ok host, Ok port, Ok user, Ok database, Ok password_env -> (
          match (tls_of tls, Option.map trust_of trust) with
          | Error t, _ -> Printf.eprintf "nl-sql: --tls %s: expected off, login-only or required\n" t; 2
          | _, Some (Error t) -> Printf.eprintf "nl-sql: --trust %s: expected ca-bundle, fingerprint:sha256:<hex> or trust-any\n" t; 2
          | Ok tls, None when tls <> Nl_rt_mssql.Off -> prerr_endline "nl-sql: --tls needs --trust (ca-bundle, fingerprint:sha256:<hex> or trust-any)"; 2
          | Ok tls, trust -> (
              let trust = match trust with Some (Ok t) -> t | _ -> Nl_rt_mssql.Trust_any in
              match Sys.getenv_opt password_env with
              | None -> Printf.eprintf "nl-sql: --password-env %s: the variable is not set\n" password_env; 2
              | Some password ->
                  let config = Nl_rt_mssql.make_config ~host ~port ~user ~password ~database ~tls ~trust in
                  Eio_main.run @@ fun env ->
                  Eio.Switch.run @@ fun sw ->
                  match Nl_rt_mssql.connect sw (Eio.Stdenv.net env :> Nl_rt_eio.net) (Eio.Stdenv.clock env :> Nl_rt_eio.clock) config with
                  | Error e ->
                      failed (Printf.sprintf "%s:%d/%s" host port database) (match e with Connection m -> m | Query (n, m) -> n ^ ": " ^ m | Decode _ -> "decode");
                      1
                  | Ok conn ->
                      Fun.protect ~finally:(fun () -> Nl_rt_mssql.close conn) (fun () ->
                          let rec go acc = function
                            | [] -> Ok (List.rev acc)
                            | (n, t) :: rest -> (
                                match Nl_rt_mssql.describe_rows conn t with
                                | Ok rows -> go ((n, rows) :: acc) rest
                                | Error (Nl_rt.Sql.Query (c, m)) -> Error (n ^ ": " ^ c ^ ": " ^ m)
                                | Error (Connection m) -> Error (n ^ ": " ^ m)
                                | Error (Decode _) -> Error (n ^ ": a catalog row did not decode"))
                          in
                          match Result.bind (go [] texts) Nl.Sql_schema.of_catalog with
                          | Ok s -> print_string (Nl.Sql_schema.to_string s); 0
                          | Error m -> failed database m; 1))))

let schema_cmd =
  let opt c n docv doc = Arg.(value & opt (some c) None & info [ n ] ~docv ~doc) in
  Cmd.v
    (Cmd.info "schema" ~doc:"Print a SQL Server database's schema snapshot (tables, columns, keys, foreign keys, checks, triggers) as JSON for a (sql-policy ..) item.")
    Term.(
      const schema_run
      $ Arg.(value & opt (enum [ ("pg", `Pg); ("mssql", `Mssql) ]) `Mssql & info [ "dialect" ] ~docv:"DIALECT" ~doc:"mssql (the default); pg is not supported.")
      $ opt Arg.string "host" "HOST" "Server host name or address (TCP only)."
      $ opt Arg.int "port" "PORT" "Server port."
      $ opt Arg.string "user" "USER" "User name."
      $ opt Arg.string "database" "DB" "Database name."
      $ opt Arg.string "password-env" "VAR" "The environment variable that holds the password (never the password itself)."
      $ Arg.(value & flag & info [ "dry-run" ] ~doc:"Print the catalog queries; do not connect.")
      $ Arg.(value & opt string "required" & info [ "tls" ] ~docv:"MODE" ~doc:"off, login-only or required (the default).")
      $ Arg.(value & opt (some string) None & info [ "trust" ] ~docv:"TRUST" ~doc:"ca-bundle, fingerprint:sha256:<hex> or trust-any; needed unless --tls off."))

(* ---- nl-sql migrate ----

   plan: pure (reads the files, prints Sql_migrate.plan_text, the diagnostics on stderr). Status and apply: the pure
   checks first and without connecting (Sql_migrate.preflight: the approval for apply, the test marker, the plan's
   refusals; then the password variable), and only then a connection. Names are the files' basenames (no
   --root). Exit 0 ok, 1 refused or failed, 2 usage. The tests run plan and the refusals of status and apply
   that come before any connection. *)

module M = Nl.Sql_migrate

let print_diags ds =
  flush stdout;
  List.iter (fun d -> prerr_endline (Nl.Diag.to_text d)) ds

let read_inputs files = List.map (fun f -> (Filename.basename f, In_channel.with_open_bin f In_channel.input_all)) files

let mdialect = function `Pg -> M.Pg | `Mssql -> M.Mssql

let migrate_plan dialect files =
  match read_inputs files with
  | exception Sys_error m -> Printf.eprintf "nl-sql: %s\n" m; 2
  | inputs -> (
      match M.plan_files (mdialect dialect) inputs with
      | Error ds -> print_diags ds; 1
      | Ok (p, ds) ->
          print_string (M.plan_text p);
          print_diags ds;
          if p.refusals = [] then 0 else 1)

let err_text : Nl_rt.Sql.error -> string = function
  | Connection m -> m
  | Query (c, m) -> c ^ ": " ^ m
  | Decode (Missing_column c) -> "a journal row has no column " ^ c
  | Decode (Null_column c) -> "a journal row's " ^ c ^ " is null"
  | Decode (Bad_column (c, _)) -> "a journal row's " ^ c ^ " did not decode"

let write_err_text : _ Nl_rt.Sql.write_error -> string = function
  | Conflict () -> "the journal already records this name"
  | Check n -> "check constraint " ^ n
  | Foreign_key n -> "foreign key " ^ n
  | Not_null c -> "null in " ^ c
  | Failed e -> err_text e

let sql_value : M.value -> Nl_rt.Sql.value = function M.Text s -> Some s | Int n -> Some (string_of_int n) | Null -> None

(* a journal row by column name: name, sha256, env, approver (nullable), batches *)
let journal_row (r : Nl_rt.Sql.row) : (M.row, Nl_rt.Sql.decode_error) result =
  let get k = match List.assoc_opt k r with Some v -> Ok v | None -> Error (Nl_rt.Sql.Missing_column k) in
  let req k = Result.bind (get k) (function Some v -> Ok v | None -> Error (Nl_rt.Sql.Null_column k)) in
  let ( let* ) = Result.bind in
  let* name = req "name" in
  let* sha256 = req "sha256" in
  let* env = req "env" in
  let* approver = get "approver" in
  let* b = req "batches" in
  match int_of_string_opt (String.trim b) with
  | Some batches -> Ok { M.name; sha256; env; approver; batches }
  | None -> Error (Bad_column ("batches", b))

let first_cell (r : Nl_rt.Sql.row) = match r with (_, v) :: _ -> Ok v | [] -> Error (Nl_rt.Sql.Missing_column "exists")
let truthy_cell = function Some ("t" | "true" | "1") -> true | _ -> false

(* the ops <-> transaction mapping: [with_tx body] is the runtime's [transaction]; the handle it lends is put in
   [tx] for the body's duration, and [exec_batch] and [insert_row] run on it (outside a body they refuse). The
   runtime commits on the body's Ok and rolls back on its Error (Rolled_back e: e unchanged); a refused begin or commit,
   or a failed rollback, is Tx_failed (its text), a commit in doubt Unknown. The journal's catalog check, read and
   create run on the outer connection, outside any file's transaction. *)
let tx_result (o : (unit, string Nl_rt.Sql.tx_error) Nl_rt.Outcome.t) =
  match o with
  | Done () -> Ok ()
  | Refused (Rolled_back e) -> Error e
  | Refused (Tx_failed err) -> Error (err_text err)
  | Unknown (Tx_failed err) -> Error ("the commit is in doubt: " ^ err_text err)
  (* unreachable: neither runtime's [transaction] returns this constructor (a failed rollback is
     [Refused (Tx_failed _)]); the arm is here for exhaustiveness only *)
  | Unknown (Rolled_back _) -> Error "the rollback failed"

let in_tx tx body =
  fun inner ->
    tx := Some inner;
    Fun.protect ~finally:(fun () -> tx := None) body

let on_tx tx f = match !tx with Some c -> f c | None -> Error "outside a migration's transaction"

let pg_ops conn : M.ops =
  let tx = ref None in
  let read text rows = Nl_rt.Sql.read_query text Nl_rt.Sql.no_params rows in
  { journal_exists =
      (fun () ->
        match Nl_rt_sql.fetch conn (read (M.journal_exists_query M.Pg) first_cell) () with
        | Ok [ v ] -> Ok (truthy_cell v)
        | Ok _ -> Error "the catalog check returned no row"
        | Error e -> Error (err_text e));
    create_journal = (fun () -> Result.map_error err_text (Result.map ignore (Nl_rt_sql.exec_batch conn (M.journal_ddl M.Pg))));
    read_journal = (fun () -> Result.map_error err_text (Nl_rt_sql.fetch conn (read (M.journal_select M.Pg) journal_row) ()));
    with_tx = (fun body -> tx_result (Nl_rt_sql.transaction conn (in_tx tx body)));
    exec_batch = (fun text -> on_tx tx (fun c -> Result.map_error err_text (Nl_rt_sql.exec_batch c text)));
    insert_row =
      (fun row ->
        on_tx tx (fun c ->
            (* the pinned text's $1..$5 are bound positionally: [names] are the positions, no value is spliced in *)
            let text, values = M.journal_insert M.Pg ~database:"" row in
            let names = List.mapi (fun i _ -> string_of_int (i + 1)) values in
            let q =
              { (Nl_rt.Sql.write_query text (fun () -> List.combine names (List.map sql_value values)) Nl_rt.Sql.no_rows
                   (fun (_ : string) : unit option -> None))
                with
                Nl_rt.Sql.names }
            in
            match Nl_rt_sql.exec c q () with Done _ -> Ok () | Refused e | Unknown e -> Error (write_err_text e))) }

let mssql_ops ~database conn : M.ops =
  let tx = ref None in
  let rows text = Result.map_error err_text (Nl_rt_mssql.describe_rows conn text) in
  let ptypes : (string * Nl_rt.Sql.sqltype) list =
    [ ("p1", Nvarchar (Some 200)); ("p2", Nvarchar (Some 64)); ("p3", Nvarchar (Some 16)); ("p4", Nvarchar (Some 400)); ("p5", Int I4); ("p6", Nvarchar (Some 128)) ]
  in
  { journal_exists =
      (fun () ->
        match rows (M.journal_exists_query M.Mssql) with
        | Ok [ r ] -> Result.map_error (fun _ -> "the catalog check returned no column") (Result.map truthy_cell (first_cell r))
        | Ok _ -> Error "the catalog check returned no row"
        | Error e -> Error e);
    create_journal = (fun () -> Result.map_error err_text (Result.map ignore (Nl_rt_mssql.exec_batch conn (M.journal_ddl M.Mssql))));
    read_journal =
      (fun () ->
        Result.bind (rows (M.journal_select M.Mssql)) (fun rs ->
            List.fold_right
              (fun r acc ->
                Result.bind acc (fun l -> Result.map (fun x -> x :: l) (Result.map_error (fun e -> err_text (Decode e)) (journal_row r))))
              rs (Ok [])));
    with_tx = (fun body -> tx_result (Nl_rt_mssql.transaction conn (in_tx tx body)));
    exec_batch = (fun text -> on_tx tx (fun c -> Result.map_error err_text (Nl_rt_mssql.exec_batch c text)));
    insert_row =
      (fun row ->
        on_tx tx (fun c ->
            (* @p1..@p6 (p6 the configured database, for the guard), typed: sent through sp_executesql, no value is spliced in *)
            let text, values = M.journal_insert M.Mssql ~database row in
            let names = List.mapi (fun i _ -> "p" ^ string_of_int (i + 1)) values in
            let q =
              Nl_rt.Sql.mssql_write_query text (fun () -> List.combine names (List.map sql_value values)) ptypes Nl_rt.Sql.no_rows
                (fun (_ : string) : unit option -> None)
            in
            match Nl_rt_mssql.exec c q () with Done _ -> Ok () | Refused e | Unknown e -> Error (write_err_text e))) }

type conn_flags = { host : string; port : int; user : string; database : string; password_env : string; tls : string; trust : string option }

let dialect_name = function `Pg -> "pg" | `Mssql -> "mssql"

let regenerate_hint dialect cf =
  Printf.printf "regenerate: nl-sql describe --dialect %s --host %s --port %d --user %s --database %s --password-env %s%s QUERY.sql… | nl sql-gen …\n"
    (dialect_name dialect) cf.host cf.port cf.user cf.database cf.password_env
    (match dialect with `Mssql -> " --tls " ^ cf.tls ^ (match cf.trust with Some t -> " --trust " ^ t | None -> "") | `Pg -> "")

(* the MSSQL --tls/--trust words, checked before anything else (a usage error, exit 2); [Ok None] under
   Postgres *)
let mssql_tls dialect cf =
  match dialect with
  | `Pg -> Ok None
  | `Mssql -> (
      match (tls_of cf.tls, Option.map trust_of cf.trust) with
      | Error t, _ -> Error (Printf.sprintf "--tls %s: expected off, login-only or required" t)
      | _, Some (Error t) -> Error (Printf.sprintf "--trust %s: expected ca-bundle, fingerprint:sha256:<hex> or trust-any" t)
      | Ok tls, None when tls <> Nl_rt_mssql.Off -> Error (Printf.sprintf "--tls %s needs --trust" cf.tls)
      | Ok tls, trust -> Ok (Some (tls, match trust with Some (Ok t) -> t | _ -> Nl_rt_mssql.Trust_any (* ignored under --tls off *))))

(* the connected half: [k ops] inside Eio_main.run with a live connection; a connection error is sql/migration-failed *)
let with_ops dialect cf tls password k =
  let conn_failed m =
    print_diags [ Nl.Diag.make ~code:"sql/migration-failed" ~span:{ Nl.Loc.dummy with file = "nl_migrations" } ~path:[]
                    (Printf.sprintf "cannot connect to %s:%d/%s: %s" cf.host cf.port cf.database (M.clip 100 m)) ];
    1
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
  match dialect with
  | `Pg -> (
      match Nl_rt_sql.connect net (Nl_rt_sql.make_config ~host:cf.host ~port:cf.port ~user:cf.user ~password ~database:cf.database) with
      | Error e -> conn_failed (err_text e)
      | Ok conn -> Fun.protect ~finally:(fun () -> Nl_rt_sql.close conn) (fun () -> k (pg_ops conn)))
  | `Mssql -> (
      match tls with
      | None -> invalid_arg "with_ops: mssql_tls gives Some under mssql"
      | Some (tls, trust) -> (
          let config =
            Nl_rt_mssql.make_config ~host:cf.host ~port:cf.port ~user:cf.user ~password ~database:cf.database ~tls ~trust
          in
          match Nl_rt_mssql.connect sw net (Eio.Stdenv.clock env :> Nl_rt_eio.clock) config with
          | Error e -> conn_failed (err_text e)
          | Ok conn -> Fun.protect ~finally:(fun () -> Nl_rt_mssql.close conn) (fun () -> k (mssql_ops ~database:cf.database conn))))

(* status and apply: every pure check before any connection *)
let migrate_connected mode dialect env cf approval_env files =
  match mssql_tls dialect cf with
  | Error m -> Printf.eprintf "nl-sql: %s\n" m; 2
  | Ok tls -> (
  match read_inputs files with
  | exception Sys_error m -> Printf.eprintf "nl-sql: %s\n" m; 2
  | inputs -> (
      let under_test = Nl_rt.Deploy.marked ~getenv:Sys.getenv_opt ~in_process:false in
      match M.preflight ~mode ~env ~approval_env ~password_env:cf.password_env ~getenv:Sys.getenv_opt ~under_test (mdialect dialect) inputs with
      | Error ds -> print_diags ds; 1
      | Ok (approver, plan, warnings) -> (
          print_diags warnings;
          match Sys.getenv_opt cf.password_env with
          | None | Some "" -> Printf.eprintf "nl-sql: --password-env %s: the variable is not set\n" cf.password_env; 2
          | Some password ->
              with_ops dialect cf tls password (fun ops ->
                  match mode with
                  | `Status -> (
                      match M.status ops ~env plan with
                      | Ok r -> print_string (M.status_text r); 0
                      | Error d -> print_diags [ d ]; 1)
                  | `Apply -> (
                      match M.apply ops ~env ~approver plan with
                      | Ok r ->
                          Printf.printf "applied: %s\n" (if r.applied = [] then "none" else String.concat ", " r.applied);
                          if r.skipped <> [] then Printf.printf "already applied: %s\n" (String.concat ", " r.skipped);
                          if r.applied <> [] then regenerate_hint dialect cf;
                          0
                      | Error d -> print_diags [ d ]; 1)))))

let dialect_arg =
  Arg.(value & opt (enum [ ("pg", `Pg); ("mssql", `Mssql) ]) `Pg & info [ "dialect" ] ~docv:"DIALECT" ~doc:"pg (the default) or mssql.")

let files_arg = Arg.(non_empty & pos_all string [] & info [] ~docv:"FILE.sql")

let migrate_plan_cmd =
  Cmd.v
    (Cmd.info "plan" ~doc:"Check migration files and print the plan; never connects.")
    Term.(const migrate_plan $ dialect_arg $ files_arg)

let conn_flags_term =
  let req c n docv doc = Arg.(required & opt (some c) None & info [ n ] ~docv ~doc) in
  Term.(
    const (fun host port user database password_env tls trust -> { host; port; user; database; password_env; tls; trust })
    $ req Arg.string "host" "HOST" "Server host name or address (TCP only)."
    $ req Arg.int "port" "PORT" "Server port."
    $ req Arg.string "user" "USER" "User name."
    $ req Arg.string "database" "DB" "Database name."
    $ req Arg.string "password-env" "VAR" "The environment variable that holds the password (never the password itself)."
    $ Arg.(value & opt string "required" & info [ "tls" ] ~docv:"MODE" ~doc:"mssql: off, login-only or required (the default).")
    $ Arg.(value & opt (some string) None & info [ "trust" ] ~docv:"TRUST"
             ~doc:"mssql: the server certificate check, ca-bundle, fingerprint:sha256:<hex> or trust-any; needed unless --tls off."))

let env_arg =
  Arg.(required & opt (some (enum [ ("dev", "dev"); ("test", "test"); ("staging", "staging"); ("prod", "prod") ])) None
       & info [ "env" ] ~docv:"ENV" ~doc:"The deployment: dev, test, staging or prod; recorded in the journal and checked against it.")

let migrate_status_cmd =
  Cmd.v
    (Cmd.info "status" ~doc:"Print which migrations the database's journal records as applied, changed or missing.")
    Term.(const (fun d e cf files -> migrate_connected `Status d e cf None files) $ dialect_arg $ env_arg $ conn_flags_term $ files_arg)

let migrate_apply_cmd =
  Cmd.v
    (Cmd.info "apply" ~doc:"Apply the pending migrations, each file in one transaction, and record them in the journal.")
    Term.(
      const (fun d e cf a files -> migrate_connected `Apply d e cf a files)
      $ dialect_arg $ env_arg $ conn_flags_term
      $ Arg.(value & opt (some string) None & info [ "approval-env" ] ~docv:"VAR"
               ~doc:"The environment variable whose non-empty value is the approval (needed for --env prod); only VAR and the value's sha256 are recorded.")
      $ files_arg)

let migrate_cmd =
  Cmd.group (Cmd.info "migrate" ~doc:"Plan, inspect and apply SQL migration files (NNN-name.sql).")
    [ migrate_plan_cmd; migrate_status_cmd; migrate_apply_cmd ]

let () =
  let code = Cmd.eval' (Cmd.group (Cmd.info "nl-sql" ~version:"nl-sql 0.0") [ describe_cmd; schema_cmd; migrate_cmd ]) in
  exit (if code = Cmd.Exit.cli_error then 2 else code)
