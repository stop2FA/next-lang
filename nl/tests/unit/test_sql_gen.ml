(* nl sql-gen, the pure generator of one module per query (.nli + .ml), its goldens
   (which compile against nl_rt and check under nl), and nl-sql describe's --dry-run (the only path that runs here:
   nothing in this file connects to a database). *)

module G = Nl.Sql_gen

let show_list l = "[" ^ String.concat "; " l ^ "]"
let read path = In_channel.with_open_bin path In_channel.input_all
let write path s = Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc s)
let ls dir = if Sys.file_exists dir then (let a = Sys.readdir dir in Array.sort compare a; Array.to_list a) else []
let fixture f = Yojson.Safe.from_string (Run.read ("nl/tests/unit/sql/" ^ f))
let golden f = Run.read ("nl/tests/unit/sql/gen/" ^ f)
let codes ds = List.map Nl.Diag.code ds
let has hay needle = let n = String.length needle in let rec go i = i + n <= String.length hay && (String.sub hay i n = needle || go (i + 1)) in go 0
let lacks hay needle = if has hay needle then failwith (Printf.sprintf "unexpected %S in:\n%s" needle hay)

let gen ?(authed = []) ?root ~source describe =
  let out = Filename.concat (Testlib.temp_dir "nl-sql-gen" "") "out" in
  (out, G.run ~source ~describe ~out ~authed ~root)

let ok_or_fail = function Ok ws -> ws | Error ds -> failwith ("errors: " ^ show_list (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds))
let err_or_fail = function Error ds -> ds | Ok _ -> failwith "expected errors"

(* a one-query describe document *)
let one ?(mode = "read") ?(params = "[]") ?(columns = "null") ?(file = "q.sql") ?(text = "select 1") () =
  Yojson.Safe.from_string
    (Printf.sprintf
       {|{"describe_at": "2026-01-01T00:00:00Z", "database": "d", "queries": [{"file": %S, "text": %S, "mode": %S, "target": null, "params": %s, "columns": %s, "conflicts": []}]}|}
       file text mode params columns)

let col ?(notnull = true) ?(modifier = -1) name typname =
  Printf.sprintf {|{"name": %S, "typname": %S, "notnull": %b, "modifier": %d}|} name typname notnull modifier

let exe rel = Filename.concat (Run.repo_root ()) ("nl/_build/default/" ^ rel)

(* [cmd args] from [cwd]: exit code, stdout, stderr; [env] replaces nothing but adds/overrides variables *)
let run_cmd ~cwd prog args =
  let out = Testlib.temp_file "nl-sql" ".out" and err = Testlib.temp_file "nl-sql" ".err" in
  let cmd = Filename.quote_command prog args ~stdout:out ~stderr:err in
  let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote cwd) cmd) in
  let o = read out and e = read err in
  Sys.remove out;
  Sys.remove err;
  (code, o, e)

let blog_files =
  [ "blogPosts"; "blogTagCount"; "blogTouch"; "blogPurge" ]

let init () =
  Run.register "sql-gen: name_of_file" (fun () ->
    Run.eq ~show:Fun.id (G.name_of_file "blog/posts.sql") "blog-posts";
    Run.eq ~show:Fun.id (G.name_of_file "shop/getTotal..sql") "shop-get-total";
    Run.eq ~show:Fun.id (G.name_of_file "staff/notesByDate.sql") "staff-notes-by-date";
    Run.eq ~show:Fun.id (G.name_of_file "a__b/C d.sql") "a-b-c-d";
    Run.eq ~show:Fun.id (G.relative ~root:(Some "db") "db/blog/posts.sql") "blog/posts.sql";
    Run.eq ~show:Fun.id (G.relative ~root:(Some "db/") "other/x.sql") "other/x.sql";
    Run.eq ~show:Fun.id (G.module_of_name "blog-posts") "BlogPosts";
    Run.eq ~show:Fun.id (G.module_of_name "shop-get-total") "ShopGetTotal";
    Run.eq ~show:Fun.id (G.file_base_of_name "insert-order") "insertOrder";
    Run.eq ~show:Fun.id (G.module_of_name "2fa-check") "N2faCheck");

  Run.register "sql-gen: type map" (fun () ->
    let show = function
      | Ok (t, None) -> t
      | Ok (t, Some `Naive_timestamp) -> t ^ " +naive-timestamp"
      | Ok (t, Some `Numeric_scale) -> t ^ " +numeric-scale"
      | Error `Unsupported -> "unsupported"
    in
    let ty ?(modifier = -1) ?(notnull = true) typname = show (G.nl_type_of ~typname ~modifier ~notnull) in
    let scale s = (12 lsl 16) lor s + 4 in
    List.iter
      (fun (got, want) -> Run.eq ~show:Fun.id got want)
      [ (ty "int2", "int"); (ty "int4", "int"); (ty "int8", "int"); (ty "bool", "bool");
        (ty "text", "string"); (ty "varchar", "string"); (ty "bpchar", "string"); (ty "name", "string");
        (ty "uuid", "string"); (ty "citext", "string"); (ty "float4", "float"); (ty "float8", "float");
        (ty ~modifier:(scale 2) "numeric", "Decimal.cents"); (ty ~modifier:(scale 4) "numeric", "Decimal.bp");
        (ty ~modifier:(scale 6) "numeric", "Decimal.micros"); (ty ~modifier:(scale 3) "numeric", "string +numeric-scale");
        (ty "numeric", "string +numeric-scale"); (ty "timestamptz", "Instant.t");
        (ty "timestamp", "string +naive-timestamp"); (ty "date", "Date.t"); (ty "json", "string"); (ty "jsonb", "string");
        (ty "bytea", "string"); (ty "_int4", "unsupported"); (ty "interval", "unsupported");
        (ty ~notnull:false "int4", "(option int)"); (ty ~notnull:false ~modifier:(scale 2) "numeric", "(option Decimal.cents)");
        (ty ~notnull:false "timestamp", "(option string) +naive-timestamp") ]);

  Run.register "sql-gen: goldens" (fun () ->
    let out, r = gen ~source:"describe-blog.json" (fixture "describe-blog.json") in
    Run.eq ~show:show_list (codes (ok_or_fail r)) [];
    Run.eq ~show:show_list (ls out) (List.sort compare (List.concat_map (fun b -> [ b ^ ".ml"; b ^ ".nli" ]) blog_files));
    List.iter
      (fun f -> Run.eq ~show:(fun s -> f ^ ":\n" ^ s) (read (Filename.concat out f)) (golden f))
      (ls out);
    let out, r = gen ~source:"describe-order.json" (fixture "describe-order.json") in
    Run.eq ~show:show_list (codes (ok_or_fail r)) [ "sql/numeric-scale" ];
    Run.eq ~show:show_list (ls out) [ "insertOrder.ml"; "insertOrder.nli" ];
    List.iter (fun f -> Run.eq ~show:(fun s -> f ^ ":\n" ^ s) (read (Filename.concat out f)) (golden f)) (ls out);
    let nli = golden "insertOrder.nli" in
    Run.contains nli "(type conflict (| Orders-pkey Orders-invoice-key))";
    Run.contains nli "(val query : (Sql.query params row (Sql.write conflict)))";
    Run.contains (golden "blogPosts.nli") "(val query : (Sql.query params row Sql.read))";
    Run.contains (golden "blogTagCount.nli") "(val query : (Sql.query unit row Sql.read))";
    Run.contains (golden "blogTouch.nli") "(val query : (Sql.query params unit (Sql.write conflict)) (countable))";
    Run.contains (golden "blogPurge.nli") "(val query : (Sql.query params row (Sql.write Sql.any-conflict)))";
    (* the module carries the ORIGINAL text: the runtime rewrites, the generator never writes $N *)
    Run.contains (golden "blogPosts.ml") "@author and p.id > @after";
    lacks (golden "blogPosts.ml") "$1";
    (* the .nli carries no header; the .ml keeps its OCaml comment *)
    lacks (golden "blogPosts.nli") ";";
    lacks (golden "blogPosts.nli") "generated";
    Run.contains (golden "blogPosts.ml") "(* generated by nl sql-gen from describe-blog.json (describe_at 2026-01-01T00:00:00Z); regenerate, do not edit *)\n");

  (* a bare DML write's query val is (countable); a returning or a read is not *)
  Run.register "sql-gen: (countable) on bare DML" (fun () ->
    let nli_of ?mode ?columns text =
      let out, r = gen ~source:"q.json" (one ?mode ?columns ~text ()) in
      ignore (ok_or_fail r);
      read (Filename.concat out "q.nli")
    in
    Run.contains (nli_of ~mode:"write" "update posts set a = 1") "(val query : (Sql.query unit unit (Sql.write Sql.any-conflict)) (countable))";
    let ret = nli_of ~mode:"write" ~columns:("[" ^ col "id" "int4" ^ "]") "insert into posts (a) values (1) returning id" in
    Run.contains ret "(val query : (Sql.query unit row (Sql.write Sql.any-conflict)))";
    lacks ret "(countable)";
    lacks (nli_of ~mode:"write" "create table t (a int)") "(countable)";
    lacks (nli_of "select 1") "(countable)";
    lacks (golden "insertOrder.nli") "(countable)");

  (* the generator twin of lint/sql-status-write on a described update; a warning, the module still written *)
  Run.register "sql-gen: status-write warning" (fun () ->
    let id = {|[{"name": "id", "typname": "int4"}]|} in
    let warns ?(mode = "write") ?(params = id) text = ok_or_fail (snd (gen ~source:"d.json" (one ~mode ~params ~text ()))) in
    let ws = warns "update jobs set status = 'running' where id = @id" in
    Run.eq ~show:show_list (codes ws) [ "sql/status-write" ];
    Run.eq ~show:Fun.id (List.hd ws).message
      "`update` sets `status` with no status precondition; add `where status = …` and treat zero rows as stale";
    Run.eq ~show:show_list (codes (warns "update jobs set status = 'running' where id = @id and (status = 'waiting' or status = 'retry')")) [];
    Run.eq ~show:show_list (codes (warns "update jobs set title = 'x' where id = @id")) [];
    Run.eq ~show:show_list (codes (warns ~params:"[]" "insert into jobs (status) values ('a')")) [];
    (* the .nli is still written *)
    let out, r = gen ~source:"d.json" (one ~mode:"write" ~params:id ~text:"update jobs set status = 'finished' where id = @id" ()) in
    ignore (ok_or_fail r);
    Run.contains (read (Filename.concat out "q.nli")) "(countable)";
    (* MSSQL: the T-SQL lexer reads the text *)
    let m =
      Yojson.Safe.from_string
        {|{"dialect": "mssql", "describe_at": "t", "database": "d", "queries": [{"file": "q.sql", "text": "update [jobs] set [status] = 'finished' where id = @id", "mode": "write", "target": null, "params": [{"name": "id", "typname": "int", "precision": 10, "scale": 0, "maxlen": 4}], "columns": null, "conflicts": []}]}|}
    in
    let mw = ok_or_fail (snd (gen ~source:"d.json" m)) in
    Run.eq ~show:show_list (codes mw) [ "sql/status-write" ];
    (* the one message function: the column in both places *)
    Run.eq ~show:Fun.id (List.hd mw).message (Nl.Sql_lint_text.status_write_message "status");
    Run.eq ~show:Fun.id (List.hd (warns "update jobs set job_status = 'finished' where id = @id")).message
      "`update` sets `job_status` with no status precondition; add `where job_status = …` and treat zero rows as stale");

  (* object conflict entries carry kind and columns; the .nli has no note
     line (the conflict variant carries the constraints), the .ml notes the kinds in an OCaml comment above its type *)
  Run.register "sql-gen: conflict kinds noted in the .ml, never in the .nli" (fun () ->
    let out, r = gen ~source:"describe-kinds.json" (fixture "describe-kinds.json") in
    Run.eq ~show:show_list (codes (ok_or_fail r)) [];
    Run.eq ~show:show_list (ls out) [ "bookSlot.ml"; "bookSlot.nli" ];
    List.iter (fun f -> Run.eq ~show:(fun s -> f ^ ":\n" ^ s) (read (Filename.concat out f)) (golden f)) (ls out);
    Run.contains (golden "bookSlot.nli")
      "(record (ref : string) (room : int) (starts-at : Instant.t) (ends-at : Instant.t)))\n(type conflict (| Bookings-pkey Bookings-ref-key Slot-excl))\n";
    lacks (golden "bookSlot.nli") ";";
    lacks (golden "insertOrder.nli") ";";
    Run.contains (golden "bookSlot.ml")
      "(* conflicts: bookings_pkey (pk: id), bookings_ref_key (unique: ref), slot_excl (exclusion: room, expr) *)\ntype conflict = ";
    (* string entries: no note *)
    lacks (golden "insertOrder.ml") "conflicts:";
    let gen_of conflicts =
      let doc =
        Printf.sprintf
          {|{"describe_at": "t", "database": "d", "queries": [{"file": "q.sql", "text": "update orders set paid = true", "mode": "write", "target": "orders", "params": [], "columns": null, "conflicts": %s}]}|}
          conflicts
      in
      let out, r = gen ~source:"q.json" (Yojson.Safe.from_string doc) in
      ignore (ok_or_fail r);
      (read (Filename.concat out "q.nli"), read (Filename.concat out "q.ml"))
    in
    let nli_of c = fst (gen_of c) and ml_of c = snd (gen_of c) in
    let strings = nli_of {|["orders_pkey", "orders_invoice_key"]|} in
    lacks (ml_of {|["orders_pkey", "orders_invoice_key"]|}) "conflicts:";
    lacks strings ";";
    Run.contains strings "(type conflict (| Orders-pkey Orders-invoice-key))";
    (* mixed: a bare name prints alone; kind without columns prints the kind alone *)
    let mixed = nli_of {|["orders_pkey", {"name": "orders_invoice_key", "kind": "unique", "columns": ["invoice"]}, {"name": "orders_x", "kind": "exclusion"}]|} in
    Run.eq ~show:Fun.id mixed "(type conflict (| Orders-pkey Orders-invoice-key Orders-x))\n(val query : (Sql.query unit unit (Sql.write conflict)) (countable))\n";
    Run.contains (ml_of {|["orders_pkey", {"name": "orders_invoice_key", "kind": "unique", "columns": ["invoice"]}, {"name": "orders_x", "kind": "exclusion"}]|})
      "(* conflicts: orders_pkey, orders_invoice_key (unique: invoice), orders_x (exclusion) *)\ntype conflict = ";
    lacks (nli_of {|[{"name": "orders_pkey"}]|}) ";";
    (* objects without a kind: no note *)
    lacks (ml_of {|[{"name": "orders_pkey"}]|}) "conflicts:";
    (* a long list is clipped *)
    let many = String.concat ", " (List.init 12 (fun i -> Printf.sprintf {|{"name": "orders_constraint_%02d", "kind": "unique", "columns": ["c"]}|} i)) in
    let line = List.find (fun l -> String.starts_with ~prefix:"(* conflicts:" l) (String.split_on_char '\n' (ml_of ("[" ^ many ^ "]"))) in
    Run.eq ~show:string_of_int (String.length line) (3 + 160 + 3);
    Run.eq ~show:Fun.id (String.sub line (String.length line - 6) 6) "... *)";
    Run.contains (ml_of {|[{"name": "orders_k", "kind": "unique", "columns": ["a*)b", "c\"d", "e(*f"]}]|})
      "(* conflicts: orders_k (unique: a* )b, c'd, e( *f) *)\ntype conflict = ";
    let out, r = gen ~source:"x*)\"(*.json" (one ()) in
    ignore (ok_or_fail r);
    Run.contains (read (Filename.concat out "q.ml")) "(* generated by nl sql-gen from x* )'( *.json (describe_at ";
    (* neither a string nor an object *)
    match G.parse (Yojson.Safe.from_string {|{"describe_at": "t", "queries": [{"file": "q.sql", "text": "select 1", "mode": "read", "target": null, "params": [], "columns": null, "conflicts": [1]}]}|}) with
    | Error m -> Run.contains m "neither a string nor an object"
    | Ok _ -> failwith "a numeric conflict parsed");

  Run.register "sql-gen: name clash writes nothing" (fun () ->
    let out, r = gen ~source:"describe-clash.json" (fixture "describe-clash.json") in
    Run.eq ~show:show_list (codes (err_or_fail r)) [ "sql/name-clash" ];
    Run.eq ~show:show_list (ls out) [];
    (* two columns that sanitise to one field *)
    let d = one ~columns:("[" ^ col "createdAt" "int4" ^ ", " ^ col "created_at" "int4" ^ "]") () in
    let out, r = gen ~source:"d.json" d in
    Run.eq ~show:show_list (codes (err_or_fail r)) [ "sql/name-clash" ];
    Run.eq ~show:show_list (ls out) [];
    (* the clash is keyed on the OCaml module name: a/1.sql (a-1) and a1.sql (a1) are both A1 *)
    let d =
      Yojson.Safe.from_string
        {|{"describe_at": "t", "database": "d", "queries": [
           {"file": "a/1.sql", "text": "select 1", "mode": "read", "target": null, "params": [], "columns": null, "conflicts": []},
           {"file": "a1.sql", "text": "select 1", "mode": "read", "target": null, "params": [], "columns": null, "conflicts": []}]}|}
    in
    let out, r = gen ~source:"d.json" d in
    let ds = err_or_fail r in
    Run.eq ~show:show_list (codes ds) [ "sql/name-clash" ];
    Run.contains (List.hd ds).message "`A1`";
    Run.eq ~show:show_list (ls out) [];
    (* a module named like an OCaml module the emitted code references *)
    let out, r = gen ~source:"d.json" (one ~file:"list.sql" ()) in
    Run.eq ~show:show_list (codes (err_or_fail r)) [ "sql/name-clash" ];
    Run.eq ~show:show_list (ls out) []);

  Run.register "sql-gen: unsupported type skips only its query" (fun () ->
    let out, r = gen ~source:"describe-unsupported.json" (fixture "describe-unsupported.json") in
    let ds = err_or_fail r in
    Run.eq ~show:show_list (codes ds) [ "sql/unsupported-type" ];
    Run.contains (List.hd ds).message "`tag_ids`";
    Run.contains (List.hd ds).message "_int4";
    Run.eq ~show:show_list (ls out) [ "count.ml"; "count.nli" ]);

  Run.register "sql-gen: authed" (fun () ->
    let d =
      Yojson.Safe.from_string
        {|{"describe_at": "2026-01-01T00:00:00Z", "database": "d", "queries": [
           {"file": "db/staff/listnotes.sql", "text": "select id from notes where @session.role", "mode": "read", "target": null,
            "params": [{"name": "session.role", "typname": "bool"}], "columns": [{"name": "id", "typname": "int4", "notnull": true, "modifier": -1}], "conflicts": []},
           {"file": "db/staff/settitle.sql", "text": "update notebooks set title = @title", "mode": "write", "target": "notebooks",
            "params": [{"name": "title", "typname": "text"}], "columns": null, "conflicts": []},
           {"file": "db/public/list.sql", "text": "select 1 as one", "mode": "read", "target": null,
            "params": [], "columns": null, "conflicts": []}]}|}
    in
    let out, r = gen ~root:"db" ~authed:[ ("staff", "session.role") ] ~source:"d.json" d in
    let ds = err_or_fail r in
    Run.eq ~show:show_list (codes ds) [ "sql/unauthed-query" ];
    Run.contains (List.hd ds).message "settitle.sql";
    Run.eq ~show:show_list (ls out) [];
    (* the names come from the file under --root when the document has none *)
    let out, r = gen ~root:"db" ~source:"d.json" d in
    ignore (ok_or_fail r);
    Run.eq ~show:show_list (ls out)
      [ "publicList.ml"; "publicList.nli"; "staffListnotes.ml"; "staffListnotes.nli"; "staffSettitle.ml"; "staffSettitle.nli" ];
    Run.contains (read (Filename.concat out "staffListnotes.nli")) "(type params (record (session-role : bool)))";
    Run.contains (read (Filename.concat out "staffListnotes.ml")) "(\"session.role\", Nl_rt.Sql.of_bool p.session_role)";
    (* a leading ./ on --root, --authed and the file is normalised; an unmatched directory warns *)
    let d =
      Yojson.Safe.from_string
        {|{"describe_at": "t", "database": "d", "queries": [
           {"file": "./db/staff/x.sql", "text": "update t set a = 1", "mode": "write", "target": "t", "params": [], "columns": null, "conflicts": []}]}|}
    in
    let _, r = gen ~root:"./db" ~authed:[ ("./staff/", "session.role") ] ~source:"d.json" d in
    Run.eq ~show:show_list (codes (err_or_fail r)) [ "sql/unauthed-query" ];
    (* an unmatched directory fails closed: an error, nothing written *)
    let out, r = gen ~root:"./db" ~authed:[ ("staffers", "session.role") ] ~source:"d.json" d in
    Run.eq ~show:show_list (codes (err_or_fail r)) [ "sql/authed-unmatched" ];
    Run.eq ~show:show_list (ls out) []);

  Run.register "sql-gen: float and other warnings" (fun () ->
    let warn cols = codes (ok_or_fail (snd (gen ~source:"d.json" (one ~columns:("[" ^ String.concat ", " cols ^ "]") ())))) in
    Run.eq ~show:show_list (warn [ col "price" "float8" ]) [ "sql/float-column" ];
    Run.eq ~show:show_list (warn [ col "ratio" "float8" ]) [];
    Run.eq ~show:show_list (warn [ col "unitPrice" "float4" ]) [ "sql/float-column" ];
    Run.eq ~show:show_list (warn [ col "price" "int4" ]) [];
    Run.eq ~show:show_list (warn [ col "at" "timestamp" ]) [ "sql/naive-timestamp" ];
    Run.eq ~show:show_list (warn [ col ~modifier:((10 lsl 16) lor 3 + 4) "x" "numeric" ]) [ "sql/numeric-scale" ];
    let ws = ok_or_fail (snd (gen ~source:"d.json" (one ~params:{|[{"name": "total", "typname": "float8"}]|} ~text:"select @total" ()))) in
    Run.eq ~show:show_list (codes ws) [ "sql/float-column" ];
    Run.contains (List.hd ws).message "parameter `total` is float8: money in a float";
    List.iter (fun (d : Nl.Diag.t) -> if String.length d.message > 160 then failwith d.message) ws;
    (* parameters are never option *)
    let out, _ = gen ~source:"d.json" (one ~params:{|[{"name": "n", "typname": "int4"}]|} ~text:"select @n" ()) in
    Run.contains (read (Filename.concat out "q.nli")) "(type params (record (n : int)))");

  (* the goldens compile against nl_rt in a scratch dune project, and the query's text is the $N form *)
  (* a parameter named like a column of its query is the field <name>-in, keyed by its wire name *)
  Run.register "sql-gen: parameter renamed beside a column" (fun () ->
    let d =
      one ~params:{|[{"name": "id", "typname": "int4"}]|} ~columns:("[" ^ col "id" "int4" ^ ", " ^ col ~notnull:false "v" "text" ^ "]")
        ~file:"byId.sql" ~text:"select id, v from t where id = @id" ()
    in
    let out, r = gen ~source:"d.json" d in
    Run.eq ~show:show_list (codes (ok_or_fail r)) [];
    let nli = read (Filename.concat out "byId.nli") and ml = read (Filename.concat out "byId.ml") in
    lacks nli ";";
    Run.contains nli "(type params (record (id-in : int (key \"id\"))))";
    Run.contains nli "(type row (record (id : int) (v : (option string))))";
    Run.contains ml "(* param `id` is field `id-in`: the row has a column `id` *)";
    Run.contains ml "type params = { id_in : int }";
    Run.contains ml "(\"id\", Nl_rt.Sql.of_int p.id_in)";
    (* it type-checks from nl *)
    let src =
      "(import ById (ocaml \"byId.nli\"))\n(open ById)\n"
      ^ "(fn args ((n : int)) : ById.params {id-in n})\n(fn get ((r : ById.row)) : int (. r id))\n(fn text () : string (Sql.text-of ById.query))\n"
    in
    let _, ds = Testlib.run ~send:false ~file:(Filename.concat out "t.nl") src in
    Run.eq ~show:show_list (List.map (fun (x : Nl.Diag.t) -> x.code ^ " " ^ x.message) (List.filter Nl.Diag.is_error ds)) [];
    (* and the .ml compiles *)
    write (Filename.concat out "main.ml") "let () = print_string (String.concat \",\" (Nl_rt.Sql.param_names ById.query))\n";
    write (Filename.concat out "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat out "dune") "(executable (name main) (libraries nl_rt))\n";
    (match Nl.Tools.run_build out with Ok () -> () | Error e -> failwith ("dune build: " ^ e));
    let code, o, e = run_cmd ~cwd:out (Filename.concat out "_build/default/main.exe") [] in
    Run.eq ~show:(fun c -> string_of_int c ^ e) code 0;
    Run.eq ~show:Fun.id o "id");

  (* messages built from long names keep their actionable tail within 160 bytes *)
  Run.register "sql-gen: long names keep the message tail" (fun () ->
    let long = String.make 120 'x' in
    let check tail (d : Nl.Diag.t) =
      if String.length d.message > 160 then failwith d.message;
      if not (String.ends_with ~suffix:tail d.message) then failwith ("tail lost: " ^ d.message)
    in
    let d = one ~file:(long ^ "/" ^ long ^ ".sql") ~columns:("[" ^ col long ("_" ^ long) ^ "]") () in
    List.iter (check "query left out") (err_or_fail (snd (gen ~source:"d.json" d)));
    let q f = Printf.sprintf {|{"file": %S, "text": "select 1", "mode": "read", "target": null, "params": [], "columns": null, "conflicts": []}|} f in
    let d = Yojson.Safe.from_string (Printf.sprintf {|{"describe_at": "t", "database": "d", "queries": [%s, %s]}|} (q (long ^ "/a.sql")) (q (long ^ "_a.sql"))) in
    List.iter (check "rename one file") (err_or_fail (snd (gen ~source:"d.json" d)));
    let d = one ~file:(long ^ "/" ^ long ^ "/q.sql") () in
    List.iter (check "every query there must filter by it") (err_or_fail (snd (gen ~authed:[ (long, long) ] ~source:"d.json" d))));

  Run.register "sql-gen: goldens compile" (fun () ->
    let d = Testlib.temp_dir "nl-sql-gen-build" "" in
    List.iter (fun b -> write (Filename.concat d (b ^ ".ml")) (golden (b ^ ".ml"))) (blog_files @ [ "insertOrder" ]);
    write (Filename.concat d "main.ml")
      "let () = print_string (Nl_rt.Sql.text_of BlogPosts.query); print_string (String.concat \",\" (Nl_rt.Sql.param_names InsertOrder.query))\n";
    write (Filename.concat d "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat d "dune") "(executable (name main) (libraries nl_rt nl_rt.sql))\n";
    (match Nl.Tools.run_build d with Ok () -> () | Error e -> failwith ("dune build: " ^ e));
    let code, o, e = run_cmd ~cwd:d (Filename.concat d "_build/default/main.exe") [] in
    Run.eq ~show:(fun c -> string_of_int c ^ e) code 0;
    Run.contains o "where p.author = $1 and p.id > $2";
    Run.contains o "invoice,total,placedAt");

  (* the generated .nli files check under nl: an importing file builds a params record, reads a row field and the text *)
  Run.register "sql-gen: goldens check under nl" (fun () ->
    let d = Testlib.temp_dir "nl-sql-gen-check" "" in
    List.iter (fun b -> write (Filename.concat d (b ^ ".nli")) (golden (b ^ ".nli"))) (blog_files @ [ "insertOrder" ]);
    let src =
      "(import BlogPosts (ocaml \"blogPosts.nli\"))\n(import BlogTouch (ocaml \"blogTouch.nli\"))\n(import InsertOrder (ocaml \"insertOrder.nli\"))\n(open BlogPosts)\n"
      ^ "(fn args ((who : string)) : BlogPosts.params {author who after 0})\n"
      ^ "(fn url ((r : BlogPosts.row)) : string (. r url))\n"
      ^ "(fn texts () : (list string) [(Sql.text-of BlogPosts.query) (Sql.text-of BlogTouch.query) (Sql.text-of InsertOrder.query)])\n"
      ^ "(fn conflict ((c : InsertOrder.conflict)) : int (match c (InsertOrder.Orders-pkey 1) (InsertOrder.Orders-invoice-key 2)))\n"
    in
    let _, ds = Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src in
    let errs = List.filter Nl.Diag.is_error ds in
    Run.eq ~show:show_list (List.map (fun (x : Nl.Diag.t) -> x.code ^ " " ^ x.message) errs) []);

  Run.register "sql-gen: nl sql-gen command" (fun () ->
    let d = Testlib.temp_dir "nl-sql-gen-cli" "" in
    write (Filename.concat d "describe.json") (Run.read "nl/tests/unit/sql/describe-order.json");
    let code, o, _ = run_cmd ~cwd:d (exe "bin/main.exe") [ "sql-gen"; "--format"; "text"; "--describe"; "describe.json"; "--out"; "db" ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ o) code 0;
    Run.contains o "sql/numeric-scale";
    Run.eq ~show:show_list (ls (Filename.concat d "db")) [ "insertOrder.ml"; "insertOrder.nli" ];
    Run.contains (read (Filename.concat d "db/insertOrder.ml")) "from describe.json (describe_at";
    let code, _, e = run_cmd ~cwd:d (exe "bin/main.exe") [ "sql-gen"; "--describe"; "describe.json"; "--out"; "db"; "--authed"; "staff" ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ e) code 2;
    Run.contains e "--authed staff: expected DIR=@NAME";
    write (Filename.concat d "clash.json") (Run.read "nl/tests/unit/sql/describe-clash.json");
    let code, o, _ = run_cmd ~cwd:d (exe "bin/main.exe") [ "sql-gen"; "--format"; "text"; "--describe"; "clash.json"; "--out"; "c" ] in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ o) code 1;
    Run.contains o "sql/name-clash");

  (* nl-sql describe: --dry-run prints the rewritten text and the catalog queries and never connects *)
  Run.register "sql-gen: describe dry-run" (fun () ->
    let d = Testlib.temp_dir "nl-sql-describe" "" in
    write (Filename.concat d "a.sql") "select url from posts where id = @post and author = @who and id <> @post";
    write (Filename.concat d "b.sql") "insert into blog.posts (url) values (@url)";
    let args = [ "describe"; "--dry-run"; "--host"; "h"; "--port"; "1"; "--user"; "u"; "--database"; "d"; "--password-env"; "NL_NONE" ] in
    let code, o, e = run_cmd ~cwd:d (exe "sql-tool/nl_sql.exe") (args @ [ "a.sql"; "b.sql" ]) in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ o ^ e) code 0;
    Run.contains o "select url from posts where id = $1 and author = $2 and id <> $1";
    Run.contains o "from pg_catalog.pg_type";
    Run.contains o "from pg_catalog.pg_attribute";
    Run.contains o "from pg_catalog.pg_constraint";
    Run.contains o "case c.contype when 'p' then 'pk' when 'u' then 'unique' else 'exclusion' end";
    Run.contains o "from pg_catalog.pg_index x join pg_catalog.pg_class i on i.oid = x.indexrelid";
    Run.contains o "and not exists (select 1 from pg_catalog.pg_constraint c where c.conindid = x.indexrelid and c.contype in ('p', 'u', 'x')) order by 1;  -- $1 = blog.posts";
    Run.contains o "and a.attnum = k.n and k.n > 0 where k.o <= x.indnkeyatts), '')";
    Run.contains o "string_agg(coalesce(a.attname::text, 'expr'), chr(31) order by k.o)";
    Run.contains o "-- a.sql (name a, read)";
    Run.contains o "-- b.sql (name b, write, target blog.posts)");

  Run.register "sql-gen: describe refuses missing option" (fun () ->
    let d = Testlib.temp_dir "nl-sql-describe" "" in
    write (Filename.concat d "a.sql") "select 1";
    let code, _, e =
      run_cmd ~cwd:d (exe "sql-tool/nl_sql.exe") [ "describe"; "--dry-run"; "--host"; "h"; "--port"; "1"; "--user"; "u"; "--database"; "d"; "a.sql" ]
    in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ e) code 2;
    Run.contains e "--password-env");

  (* nl-sql describe reports a text that is neither a read nor a write per file, continues, exits 1 *)
  Run.register "sql-gen: describe refuses a non-statement" (fun () ->
    let d = Testlib.temp_dir "nl-sql-describe" "" in
    write (Filename.concat d "a.sql") "select 1";
    write (Filename.concat d "b.sql") "begin";
    write (Filename.concat d "c.sql") "select * into t from u";
    let args = [ "describe"; "--dry-run"; "--host"; "h"; "--port"; "1"; "--user"; "u"; "--database"; "d"; "--password-env"; "NL_NONE" ] in
    let code, o, e = run_cmd ~cwd:d (exe "sql-tool/nl_sql.exe") (args @ [ "a.sql"; "b.sql"; "c.sql" ]) in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ o ^ e) code 1;
    Run.contains o "-- a.sql (name a, read)";
    lacks o "-- b.sql";
    Run.contains e "sql/describe-failed";
    Run.contains e "b.sql: neither a read nor a write statement";
    Run.contains e "c.sql: neither a read nor a write statement");

  (* sql-gen recomputes the mode and the parameter names from the text; a lying document is refused *)
  Run.register "sql-gen: lied describe refused" (fun () ->
    let lied = one ~mode:"read" ~params:{|[{"name": "nope", "typname": "int4"}]|} ~file:"lied.sql" ~text:"delete from t where id = @id" () in
    let out, r = gen ~source:"d.json" lied in
    let ds = err_or_fail r in
    Run.eq ~show:show_list (codes ds) [ "sql/describe-failed" ];
    Run.contains (List.hd ds).message "the document says read but the text is a write";
    Run.eq ~show:show_list (ls out) [];
    let wrong = one ~mode:"write" ~params:{|[{"name": "nope", "typname": "int4"}]|} ~file:"lied.sql" ~text:"delete from t where id = @id" () in
    let ds = err_or_fail (snd (gen ~source:"d.json" wrong)) in
    Run.eq ~show:show_list (codes ds) [ "sql/describe-failed" ];
    Run.contains (List.hd ds).message "params are not the text's placeholders";
    let other = one ~file:"b.sql" ~text:"begin" () in
    Run.eq ~show:show_list (codes (err_or_fail (snd (gen ~source:"d.json" other)))) [ "sql/describe-failed" ];
    (* the right document is accepted, parameter order aside *)
    let ok = one ~mode:"write" ~params:{|[{"name": "b", "typname": "int4"}, {"name": "a", "typname": "int4"}]|} ~text:"delete from t where a = @a and b = @b" () in
    ignore (ok_or_fail (snd (gen ~source:"d.json" ok))))
;

  (* the clash is keyed on the lowercased file base: hutTags.sql and huttags.sql would overwrite
     each other on a case-insensitive file system *)
  Run.register "sql-gen: name clash ignores case" (fun () ->
    let q f = Printf.sprintf {|{"file": %S, "text": "select 1", "mode": "read", "target": null, "params": [], "columns": null, "conflicts": []}|} f in
    let d = Yojson.Safe.from_string (Printf.sprintf {|{"describe_at": "t", "database": "d", "queries": [%s, %s]}|} (q "hutTags.sql") (q "huttags.sql")) in
    let out, r = gen ~source:"d.json" d in
    Run.eq ~show:show_list (codes (err_or_fail r)) [ "sql/name-clash" ];
    Run.eq ~show:show_list (ls out) []);

  (* a column or placeholder named true or false would be a keyword in the .nli: -col / -in *)
  Run.register "sql-gen: true and false renamed" (fun () ->
    let d =
      one ~params:{|[{"name": "false", "typname": "bool"}]|} ~columns:("[" ^ col "true" "bool" ^ ", " ^ col "id" "int4" ^ "]")
        ~file:"kw.sql" ~text:"select a as true, id from t where c = @false" ()
    in
    let out, r = gen ~source:"d.json" d in
    Run.eq ~show:show_list (codes (ok_or_fail r)) [];
    let nli = read (Filename.concat out "kw.nli") and ml = read (Filename.concat out "kw.ml") in
    Run.contains nli "(type params (record (false-in : bool (key \"false\"))))";
    Run.contains nli "(type row (record (true-col : bool (key \"true\")) (id : int)))";
    lacks nli ";";
    Run.contains ml "(\"false\", Nl_rt.Sql.of_bool p.false_in)";
    Run.contains ml "req \"true\"";
    let src = "(import Kw (ocaml \"kw.nli\"))\n(open Kw)\n(fn args ((b : bool)) : Kw.params {false-in b})\n(fn get ((r : Kw.row)) : bool (. r true-col))\n" in
    let _, ds = Testlib.run ~send:false ~file:(Filename.concat out "t.nl") src in
    Run.eq ~show:show_list (List.map (fun (x : Nl.Diag.t) -> x.code ^ " " ^ x.message) (List.filter Nl.Diag.is_error ds)) []);

  (* an unscaled numeric parameter is typed string and the server rounds it on assignment *)
  Run.register "sql-gen: numeric parameter rounding" (fun () ->
    let ws = ok_or_fail (snd (gen ~source:"d.json" (one ~mode:"write" ~params:{|[{"name": "x", "typname": "numeric"}]|} ~text:"insert into t (x) values (@x)" ()))) in
    Run.eq ~show:show_list (codes ws) [ "sql/numeric-scale" ];
    Run.contains (List.hd ws).message "the server rounds to the column's scale";
    if String.length (List.hd ws).message > 160 then failwith (List.hd ws).message;
    let ws = ok_or_fail (snd (gen ~source:"d.json" (one ~columns:("[" ^ col "x" "numeric" ^ "]") ()))) in
    lacks (List.hd ws).message "rounds");

  (* an outer join nulls columns the catalog calls NOT NULL *)
  Run.register "sql-gen: outer-join nullability" (fun () ->
    let nn text cols = G.outer_join_nullable text cols in
    let show (l, ns) = show_list (List.map string_of_bool l) ^ " " ^ show_list ns in
    let cols = [ ("id", Some "posts", true); ("body", Some "comments", true); ("n", None, false); ("t", Some "posts", false) ] in
    let left = "select p.id, c.body, count(*) as n, p.t from blog.posts p left join comments c on c.post_id = p.id" in
    Run.eq ~show (nn left cols) ([ true; false; false; false ], [ "body" ]);
    Run.eq ~show (nn "select p.id, c.body from posts p LEFT OUTER JOIN comments c on true" cols) ([ true; false; false; false ], [ "body" ]);
    Run.eq ~show (nn "select * from posts p right join comments c on true" cols) ([ false; false; false; false ], [ "id"; "body" ]);
    Run.eq ~show (nn "select * from posts p full outer join comments c on true" cols) ([ false; false; false; false ], [ "id"; "body" ]);
    Run.eq ~show (nn "select * from posts p join comments c on true" cols) ([ true; true; false; false ], []);
    (* the first relation cannot be told: a subquery, a function, a quoted name, a self-join *)
    Run.eq ~show (nn "select * from (select 1) p left join comments c on true" cols) ([ false; false; false; false ], [ "id"; "body" ]);
    Run.eq ~show (nn "select * from \"posts\" p left join comments c on true" cols) ([ false; false; false; false ], [ "id"; "body" ]);
    Run.eq ~show (nn "select * from posts p left join posts q on true" cols) ([ false; false; false; false ], [ "id"; "body" ]);
    Run.eq ~show (nn "select * from generate_series(1, 3) g left join posts p on true" cols) ([ false; false; false; false ], [ "id"; "body" ]);
    (* a join inside a CTE or a subquery is not the statement's *)
    Run.eq ~show (nn "with x as (select 1 from a left join b on true) select * from posts" cols) ([ true; true; false; false ], []);
    (* the describe document carries the columns made nullable; sql-gen warns *)
    let d = one ~columns:("[" ^ col ~notnull:false "body" "text" ^ "]") () in
    let d = match d with
      | `Assoc [ (k1, v1); (k2, v2); ("queries", `List [ `Assoc q ]) ] -> `Assoc [ (k1, v1); (k2, v2); ("queries", `List [ `Assoc (q @ [ ("outer_join_nullable", `List [ `String "body" ]) ]) ]) ]
      | _ -> failwith "shape" in
    let ws = ok_or_fail (snd (gen ~source:"d.json" d)) in
    Run.eq ~show:show_list (codes ws) [ "sql/outer-join-nullability" ];
    Run.contains (List.hd ws).message "`body`")

(* the MSSQL describe document (a top-level "dialect": "mssql") to Mssql.* modules
   with a ptypes list; nl-sql describe --dialect mssql only under --dry-run (nothing here connects) *)
let mssql_files = [ "holdBunks"; "nightsByHut"; "partyAccount"; "settleStay" ]

let mssql_init () =
  Run.register "sql-gen: mssql type map" (fun () ->
    let show = function
      | Ok (t, None) -> t
      | Ok (t, Some `Naive_timestamp) -> t ^ " +naive-timestamp"
      | Ok (t, Some `Numeric_scale) -> t ^ " +numeric-scale"
      | Ok (t, Some `Bp_range) -> t ^ " +bp-range"
      | Ok (t, Some `Money) -> t ^ " +money"
      | Error `Unsupported -> "unsupported"
    in
    let ty ?(notnull = true) n = let typname, size = G.system_type n in show (G.mssql_type_of ~typname ~size ~notnull) in
    let st n = let typname, size = G.system_type n in Option.value (G.mssql_sqltype ~typname ~size) ~default:"none" in
    List.iter
      (fun (got, want) -> Run.eq ~show:Fun.id got want)
      [ (ty "bit", "bool"); (ty "tinyint", "int"); (ty "smallint", "int"); (ty "int", "int"); (ty "bigint", "int");
        (ty "nvarchar(50)", "string"); (ty "varchar(max)", "string"); (ty "nchar(3)", "string"); (ty "char(2)", "string");
        (ty "uniqueidentifier", "string"); (ty "time(7)", "string");
        (ty "decimal(19,2)", "Decimal.cents"); (ty "numeric(10,4)", "Decimal.bp +bp-range"); (ty "decimal(19,6)", "Decimal.micros");
        (ty "decimal(19,3)", "string +numeric-scale"); (ty "decimal", "string +numeric-scale");
        (ty "money", "string +money"); (ty "smallmoney", "string +money"); (ty "float", "float"); (ty "real", "float");
        (ty "date", "Date.t"); (ty "datetimeoffset(7)", "Instant.t"); (ty "datetime2(7)", "string +naive-timestamp");
        (ty "datetime", "string +naive-timestamp"); (ty "smalldatetime", "string +naive-timestamp");
        (ty ~notnull:false "datetimeoffset(3)", "(option Instant.t)");
        (ty "varbinary(max)", "unsupported"); (ty "binary(16)", "unsupported"); (ty "image", "unsupported"); (ty "xml", "unsupported");
        (ty "sql_variant", "unsupported"); (ty "geography", "unsupported"); (ty "geometry", "unsupported");
        (ty "hierarchyid", "unsupported"); (ty "json", "unsupported"); (ty "text", "unsupported"); (ty "ntext", "unsupported");
        (* the parameter direction: the server's type as declared *)
        (st "int", "Nl_rt.Sql.Int Nl_rt.Sql.I4"); (st "bigint", "Nl_rt.Sql.Int Nl_rt.Sql.I8"); (st "smallint", "Nl_rt.Sql.Int Nl_rt.Sql.I2");
        (st "tinyint", "Nl_rt.Sql.Int Nl_rt.Sql.I1"); (st "bit", "Nl_rt.Sql.Bit"); (st "decimal(19,4)", "Nl_rt.Sql.Decimal (19, 4)");
        (st "numeric(12,2)", "Nl_rt.Sql.Decimal (12, 2)"); (st "money", "Nl_rt.Sql.Decimal (19, 4)"); (st "smallmoney", "Nl_rt.Sql.Decimal (10, 4)");
        (st "float", "Nl_rt.Sql.Float Nl_rt.Sql.F8"); (st "real", "Nl_rt.Sql.Float Nl_rt.Sql.F4");
        (st "nvarchar(50)", "Nl_rt.Sql.Nvarchar (Some 50)"); (st "nvarchar(max)", "Nl_rt.Sql.Nvarchar None"); (st "nchar(3)", "Nl_rt.Sql.Nvarchar (Some 3)");
        (st "varchar(20)", "Nl_rt.Sql.Varchar (Some 20)"); (st "uniqueidentifier", "Nl_rt.Sql.Guid"); (st "date", "Nl_rt.Sql.Date");
        (st "datetime2(7)", "Nl_rt.Sql.Datetime2 7"); (st "datetime", "Nl_rt.Sql.Datetime2 3"); (st "smalldatetime", "Nl_rt.Sql.Datetime2 0");
        (st "datetimeoffset(7)", "Nl_rt.Sql.Datetimeoffset 7"); (st "varbinary(max)", "Nl_rt.Sql.Varbinary None"); (st "time(7)", "none");
        (st "xml", "none") ];
    (* targets: insert/update/delete/merge at depth 0, in order, no repeats *)
    Run.eq ~show:show_list (G.tsql_targets "update [dbo].[orders] set a = 1 where id = @id") [ "[dbo].[orders]" ];
    (* spelled as written (a case-sensitive database), so two spellings are two targets *)
    Run.eq ~show:show_list (G.tsql_targets "insert into dbo.Orders (a) values (1); delete from items where o = 1; update dbo.orders set a = 2")
      [ "dbo.Orders"; "items"; "dbo.orders" ];
    Run.eq ~show:show_list (G.tsql_targets "UPDATE TOP (10) Orders SET a = 1") [ "Orders" ];
    Run.eq ~show:show_list (G.tsql_targets "delete top (5) percent from dbo.Items where o = 1") [ "dbo.Items" ];
    Run.eq ~show:show_list (G.tsql_targets "delete top ((@n)) Lines where o = 1") [ "Lines" ];
    Run.eq ~show:show_list (G.tsql_targets "insert top (1) into Audit (a) select a from t") [ "Audit" ];
    Run.eq ~show:show_list (G.tsql_targets "update /* Other */ Orders set a = N'Update X'") [ "Orders" ];
    Run.eq ~show:show_list
      (G.tsql_targets "merge into t using s on t.id = s.id when matched then update set a = s.a when not matched then insert (a) values (s.a) when not matched by source then delete;")
      [ "t" ];
    Run.eq ~show:show_list (G.tsql_targets "select a from t where b in (select c from u)") []);

  (* the spelled copy of the T-SQL lexer agrees with Sql_text.tsql_tokens once its words are lowercased,
     over the texts of test_sql_text.ml's tsql tests (comments, strings, @@names, brackets, =-, GO lines) *)
  Run.register "sql-gen: tsql_spelled_tokens agrees with tsql_tokens" (fun () ->
    let texts =
      [ "select [name] from [t] where id=@id"; "declare @n int; set @n = @count; if @n > 0 begin select a from t end";
        "select @@rowcount, @@identity where a = @a"; "insert into t (a) output inserted.id values (@a)"; "update t set a=@a";
        "select 1\nGO\nselect 2"; "set nocount on; select 1"; "select * from #t"; "update ##g set a = 1";
        "begin tran; update t set a = 1; commit"; "create table t (a int)"; "select a into t2 from t";
        "where id=@id and n=@id"; "select N'it''s @a', [we@ird], \"@q\" -- @c\n /* @d /* @e */ */ from t where x = @b and y = @b";
        "exec p @x = @y, @z = 1"; "select case when a = 1 then 'x' else 'y' end from t with (nolock)";
        "with c as (select 1 as a) select a from c"; "select top 5 with ties a from t order by a"; "select a from t union all select b from u";
        "insert into t (a) select b from u"; "delete from t where id = @id;"; "insert into t default values";
        "merge into t using u on t.id = u.id when matched then update set a = u.a when not matched then insert (a) values (u.a);";
        "insert into t values (1) select 1"; "update t set a = 1 select @@rowcount"; "select 1; select 2"; "exec p @a = 1"; "";
        "merge into t using u on t.id = u.id when matched then delete output $action;"; "select 1\nGO -- next batch\nselect 2";
        "select 1\nGO--x\nselect 2"; "select 1\n  go 2 -- twice\n"; "select 1 as go -- c\n"; "exec p @a=-1";
        "exec p @a=-@b, @c =+ 2, @d=~@e"; "select * from t where a=-@a"; "grant select on t to u"; "select 1\ngo\t-- c\nselect 2";
        "exec p @a =-1"; "exec p @a=- 1"; "exec p @a!=-1"; "select 1 from t where @a!=-1"; "SET IMPLICIT_TRANSACTIONS ON";
        "Set   Implicit_Transactions\n off"; "update t set a = 1\nset /* c */ implicit_transactions on"; "SET ANSI_DEFAULTS ON";
        "SET XACT_ABORT, IMPLICIT_TRANSACTIONS ON"; "UPDATE TOP (10) Orders SET a = 1"; "delete top (5) percent from dbo.Items where o = 1";
        "update /* Other */ Orders set a = N'Update X'"; "Select [A]]b], \"Q\"\"x\", @@ROWCOUNT, #Tmp, 1.5E3 From dbo.T -- Tail" ]
    in
    let lower = List.map (function Nl.Sql_text.Tword w -> Nl.Sql_text.Tword (String.lowercase_ascii w) | t -> t) in
    List.iter
      (fun t ->
        if lower (G.tsql_spelled_tokens t) <> Nl.Sql_text.tsql_tokens t then failwith ("spelled lexer disagrees on: " ^ t))
      texts;
    (* the spelling is kept *)
    match G.tsql_spelled_tokens "UPDATE dbo.Orders" with
    | [ Nl.Sql_text.Tword "UPDATE"; Tword "dbo"; Top "."; Tword "Orders" ] -> ()
    | _ -> failwith "spelling lost");

  Run.register "sql-gen: mssql goldens" (fun () ->
    let out, r = gen ~source:"describe-mssql-huts.json" (fixture "describe-mssql-huts.json") in
    let ds = err_or_fail r in
    (* the varbinary query alone is left out; the warnings are exactly these, in query and field order *)
    Run.eq ~show:show_list (codes ds)
      [ "sql/unsupported-type"; "sql/money-column"; "sql/float-column"; "sql/naive-timestamp"; "sql/numeric-scale"; "sql/naive-timestamp" ];
    let msg i = (List.nth ds i).Nl.Diag.message in
    Run.contains (msg 0) "`sketch`";
    Run.contains (msg 0) "varbinary";
    Run.contains (msg 1) "`cash_fee` is money: typed string; cast to decimal(19,2) for `Decimal.cents`";
    Run.contains (msg 2) "`card_amount` is float";
    (* SQL Server's name for the type *)
    Run.contains (msg 2) "use decimal(…,2)";
    Run.contains (msg 3) "column `logged_at` is datetime2";
    Run.contains (msg 4) "`levy` is decimal(19,4): Decimal.bp";
    Run.contains (msg 4) "Decimal.ticks";
    Run.contains (msg 5) "parameter `heldUntil` is datetime2";
    List.iter (fun (d : Nl.Diag.t) -> if String.length d.message > 160 || String.ends_with ~suffix:"." d.message then failwith d.message) ds;
    Run.eq ~show:show_list (ls out) (List.sort compare (List.concat_map (fun b -> [ b ^ ".ml"; b ^ ".nli" ]) mssql_files));
    List.iter (fun f -> Run.eq ~show:(fun s -> f ^ ":\n" ^ s) (read (Filename.concat out f)) (golden f)) (ls out);
    Run.contains (golden "nightsByHut.nli") "(val query : (Mssql.query params row Sql.read))";
    Run.contains (golden "nightsByHut.nli") "(night : Date.t)";
    Run.contains (golden "partyAccount.nli") "(card-amount : float)";
    Run.contains (golden "settleStay.nli") "(val query : (Mssql.query params unit (Sql.write conflict)) (countable))";
    Run.contains (golden "settleStay.nli") "(type conflict (| Pk-stays Uq-stays-booking-ref Ix-stays-lantern))";
    Run.contains (golden "holdBunks.nli") "(val query : (Mssql.query params row (Sql.write conflict)))";
    lacks (golden "holdBunks.nli") "(countable)";
    Run.contains (golden "holdBunks.nli") "(held-until : string)";
    Run.contains (golden "nightsByHut.ml") "let query = Nl_rt.Sql.mssql_read_query {sql|";
    Run.contains (golden "settleStay.ml") "let query = Nl_rt.Sql.mssql_write_query {sql|";
    Run.contains (golden "settleStay.ml") "(\"stayId\", Nl_rt.Sql.Int Nl_rt.Sql.I8)";
    Run.contains (golden "holdBunks.ml") "let query = Nl_rt.Sql.mssql_batch_query {sql|";
    Run.contains (golden "holdBunks.ml") "(\"heads\", Nl_rt.Sql.Int Nl_rt.Sql.I2)";
    Run.contains (golden "holdBunks.ml") "(\"heldUntil\", Nl_rt.Sql.Datetime2 7)";
    (* the cram case mssql.t runs nl sql-gen over its own copy of the fixture: the two must agree *)
    if Run.read "nl/tests/cram/mssql.t/describe-mssql-huts.json" <> Run.read "nl/tests/unit/sql/describe-mssql-huts.json" then
      failwith "nl/tests/cram/mssql.t/describe-mssql-huts.json differs from nl/tests/unit/sql/describe-mssql-huts.json";
    (* a long name keeps every message within 160 bytes *)
    let long = String.make 120 'x' in
    let d =
      Yojson.Safe.from_string
        (Printf.sprintf
           {|{"dialect": "mssql", "describe_at": "t", "database": "d", "queries": [{"file": "q.sql", "text": "select 1", "mode": "read", "target": null, "params": [],
              "columns": [{"name": %S, "typname": "decimal", "notnull": true, "precision": 38, "scale": 4, "maxlen": 0},
                          {"name": %S, "typname": "smallmoney", "notnull": true, "precision": 0, "scale": 0, "maxlen": 0},
                          {"name": %S, "typname": "smalldatetime", "notnull": true, "precision": 0, "scale": 0, "maxlen": 0},
                          {"name": %S, "typname": "numeric", "notnull": true, "precision": 38, "scale": 12, "maxlen": 0}], "conflicts": []}]}|}
           (long ^ "a") (long ^ "b") (long ^ "c") (long ^ "d"))
    in
    let ws = ok_or_fail (snd (gen ~source:"d.json" d)) in
    Run.eq ~show:show_list (codes ws) [ "sql/numeric-scale"; "sql/money-column"; "sql/naive-timestamp"; "sql/numeric-scale" ];
    List.iter (fun (d : Nl.Diag.t) -> if String.length d.message > 160 then failwith d.message) ws);

  (* the document's kind is recomputed with the T-SQL lexer; a Postgres document cannot say batch *)
  Run.register "sql-gen: mssql document checked" (fun () ->
    let m ?(mode = "read") ?(params = "[]") text =
      Yojson.Safe.from_string
        (Printf.sprintf
           {|{"dialect": "mssql", "describe_at": "t", "database": "d", "queries": [{"file": "q.sql", "text": %S, "mode": %S, "target": null, "params": %s, "columns": null, "conflicts": []}]}|}
           text mode params)
    in
    let ds = err_or_fail (snd (gen ~source:"d.json" (m "declare @n int; select @n"))) in
    Run.eq ~show:show_list (codes ds) [ "sql/describe-failed" ];
    Run.contains (List.hd ds).message "the document says read but the text is a batch";
    ignore (ok_or_fail (snd (gen ~source:"d.json" (m ~mode:"batch" "declare @n int; select @n"))));
    (* a read batch may be documented read-batch; a write batch may not *)
    let out, r = gen ~source:"d.json" (m ~mode:"read-batch" "declare @n int; select @n") in
    ignore (ok_or_fail r);
    let ml = List.find (fun f -> Filename.check_suffix f ".ml") (ls out) and nli = List.find (fun f -> Filename.check_suffix f ".nli") (ls out) in
    Run.contains (read (Filename.concat out ml)) "let query = Nl_rt.Sql.mssql_read_batch_query {sql|";
    Run.contains (read (Filename.concat out nli)) "Sql.read))";
    let ds = err_or_fail (snd (gen ~source:"d.json" (m ~mode:"read-batch" "declare @n int; update t set a = 1; select @n"))) in
    Run.contains (List.hd ds).message "the document says read-batch but the text is a batch";
    (* sql-gen never emits Mssql.read-flat-query: no document mode names it, and a
       flat text (two sets, or a retrieval under if/else) documented read-batch is refused as a batch *)
    List.iter
      (fun t ->
        let ds = err_or_fail (snd (gen ~source:"d.json" (m ~mode:"read-batch" t))) in
        Run.contains (List.hd ds).message "the document says read-batch but the text is a batch")
      [ "select 1 as a; select 2 as b"; "declare @c int = 1; if @c is null select 1 as a else select 2 as b" ];
    List.iter
      (fun mode -> Run.eq ~show:show_list (codes (err_or_fail (snd (gen ~source:"d.json" (m ~mode "select 1 as a; select 2 as b"))))) [ "sql/describe-failed" ])
      [ "read-flat"; "flat"; "read-flat-query" ];
    let out, r = gen ~source:"d.json" (m ~mode:"batch" "select 1 as a; select 2 as b") in
    ignore (ok_or_fail r);
    List.iter (fun f -> match Run.contains (read (Filename.concat out f)) "read_flat" with () -> failwith f | exception Failure _ -> ()) (ls out);
    Run.eq ~show:show_list (codes (err_or_fail (snd (gen ~source:"d.json" (m ~mode:"write" "create table t (a int)"))))) [ "sql/describe-failed" ];
    (* a local is no parameter: a document naming it is stale *)
    let p = {|[{"name": "n", "typname": "int", "precision": 0, "scale": 0, "maxlen": 0}]|} in
    Run.eq ~show:show_list (codes (err_or_fail (snd (gen ~source:"d.json" (m ~mode:"batch" ~params:p "declare @n int; select @n"))))) [ "sql/describe-failed" ];
    (* time has an nl leaf but no parameter type *)
    let p = {|[{"name": "at", "typname": "time", "precision": 0, "scale": 7, "maxlen": 0}]|} in
    let ds = err_or_fail (snd (gen ~source:"d.json" (m ~params:p "select 1 where @at > '10:00'"))) in
    Run.eq ~show:show_list (codes ds) [ "sql/unsupported-type" ];
    Run.contains (List.hd ds).message "parameter `at`";
    (* the parameter direction alone is missing, and the message says so *)
    Run.contains (List.hd ds).message "has type time, which nl cannot send as a parameter";
    Run.eq ~show:show_list (codes (err_or_fail (snd (gen ~source:"d.json" (one ~mode:"batch" ()))))) [ "sql/describe-failed" ]);

  (* the goldens compile against nl_rt (the wire text is the @pN rewrite) and check under nl against mssql.nli *)
  Run.register "sql-gen: mssql goldens compile" (fun () ->
    let d = Testlib.temp_dir "nl-sql-gen-mssql" "" in
    List.iter (fun b -> write (Filename.concat d (b ^ ".ml")) (golden (b ^ ".ml"))) mssql_files;
    write (Filename.concat d "main.ml")
      "let () = print_endline (String.concat \",\" (Nl_rt.Sql.param_names HoldBunks.query)); print_endline (Nl_rt.Sql.text_of SettleStay.query); print_endline (Nl_rt.Sql.text_of NightsByHut.query); print_string (Nl_rt.Sql.text_of PartyAccount.query)\n";
    write (Filename.concat d "dune-project") "(lang dune 3.0)\n";
    write (Filename.concat d "dune") "(executable (name main) (libraries nl_rt))\n";
    (match Nl.Tools.run_build d with Ok () -> () | Error e -> failwith ("dune build: " ^ e));
    let code, o, e = run_cmd ~cwd:d (Filename.concat d "_build/default/main.exe") [] in
    Run.eq ~show:(fun c -> string_of_int c ^ e) code 0;
    Run.contains o "roomId,heads,heldUntil\n";
    Run.contains o "update dbo.stays set settled = @p1, balance = @p2 where stay_id = @p3\n";
    Run.contains o "where hut_id = @p1 and opens_at >= @p2\n";
    Run.contains o "where party_ref = @p1");

  Run.register "sql-gen: mssql goldens check under nl" (fun () ->
    let d = Testlib.temp_dir "nl-sql-gen-mssql-check" "" in
    List.iter (fun b -> write (Filename.concat d (b ^ ".nli")) (golden (b ^ ".nli"))) mssql_files;
    let imports =
      "(import HoldBunks (ocaml \"holdBunks.nli\"))\n(import NightsByHut (ocaml \"nightsByHut.nli\"))\n(import PartyAccount (ocaml \"partyAccount.nli\"))\n(import SettleStay (ocaml \"settleStay.nli\"))\n"
    in
    let reads =
      "(open NightsByHut)\n"
      ^ "(fn args ((hut : int) (t : Instant.t)) : NightsByHut.params {hut-id hut after t})\n"
      ^ "(fn first ((r : NightsByHut.row)) : Date.t (. r night))\n"
      ^ "(fn note ((r : NightsByHut.row)) : (option string) (. r warden-note))\n"
      ^ "(fn levy ((r : NightsByHut.row)) : Decimal.bp (. r levy))\n"
      ^ "(fn cash ((r : PartyAccount.row)) : (option string) (. r PartyAccount.cash-fee))\n"
      ^ "(fn texts () : (list string) [(Mssql.text-of NightsByHut.query) (Mssql.text-of PartyAccount.query) (Mssql.text-of SettleStay.query) (Mssql.text-of HoldBunks.query)])\n"
      ^ "(fn names () : (list string) (Mssql.param-names HoldBunks.query))\n"
      ^ "(fn conflict ((c : SettleStay.conflict)) : int (match c (SettleStay.Pk-stays 1) (SettleStay.Uq-stays-booking-ref 2) (SettleStay.Ix-stays-lantern 3)))\n"
    and writes =
      "(open SettleStay)\n"
      ^ "(fn settle ((n : int) (b : Decimal.cents)) : SettleStay.params {settled true balance b stay-id n})\n"
      ^ "(fn run ((c : (Mssql.conn Sql.rw)) (n : int) (b : Decimal.cents)) : unit (borrow c) (match (Mssql.exec-count c SettleStay.query (settle n b)) (_ ())))\n"
    in
    List.iter
      (fun (f, body) ->
        let _, ds = Testlib.run ~send:false ~file:(Filename.concat d f) (imports ^ body) in
        let errs = List.filter Nl.Diag.is_error ds in
        Run.eq ~show:show_list (List.map (fun (x : Nl.Diag.t) -> f ^ ": " ^ x.code ^ " " ^ x.message) errs) [])
      [ ("reads.nl", reads); ("writes.nl", writes) ]);

  (* nl-sql describe --dialect mssql --dry-run prints the three statements per file and never connects *)
  Run.register "sql-gen: mssql describe dry-run" (fun () ->
    let d = Testlib.temp_dir "nl-sql-describe-mssql" "" in
    write (Filename.concat d "a.sql") "select note from dbo.orders where id = @id and note <> 'it''s' and customer = @who";
    write (Filename.concat d "b.sql") "update [dbo].[orders] set paid = @paid where id = @id";
    write (Filename.concat d "c.sql") "select * into #t from orders";
    let args = [ "describe"; "--dialect"; "mssql"; "--dry-run"; "--host"; "h"; "--port"; "1"; "--user"; "u"; "--database"; "d"; "--password-env"; "NL_NONE" ] in
    let code, o, e = run_cmd ~cwd:d (exe "sql-tool/nl_sql.exe") (args @ [ "a.sql"; "b.sql"; "c.sql" ]) in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ o ^ e) code 1;
    Run.contains o "-- a.sql (name a, read)\n";
    Run.contains o "exec sp_describe_undeclared_parameters @tsql = N'select note from dbo.orders where id = @p1 and note <> ''it''''s'' and customer = @p2'\n";
    Run.contains o
      "exec sp_describe_first_result_set @tsql = N'select note from dbo.orders where id = @p1 and note <> ''it''''s'' and customer = @p2', @params = N'<from sp_describe_undeclared_parameters>', @browse_information_mode = 1\n";
    Run.contains o "-- parameters: @p1 id, @p2 who\n-- catalog: not run: no write target\n";
    Run.contains o "-- b.sql (name b, write, target [dbo].[orders])\n";
    Run.contains o "from sys.key_constraints k where k.parent_object_id in (object_id(N'[dbo].[orders]')) and k.type in ('PK', 'UQ') union all select i.name as name, 'unique' as kind";
    Run.contains o "and i.is_unique = 1 and i.is_primary_key = 0 and i.is_unique_constraint = 0 and i.name is not null order by name";
    Run.contains o "(select quotename(c.name) from sys.index_columns ic join sys.columns c on c.object_id = ic.object_id";
    lacks o "-- c.sql";
    Run.contains e "c.sql: a `#temp` table";
    (* the trust and tls words are checked; --trust is not needed for a dry run *)
    let code, _, e = run_cmd ~cwd:d (exe "sql-tool/nl_sql.exe") (args @ [ "--tls"; "sometimes"; "a.sql" ]) in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ e) code 2;
    Run.contains e "--tls sometimes";
    let code, _, e = run_cmd ~cwd:d (exe "sql-tool/nl_sql.exe") (args @ [ "--trust"; "maybe"; "a.sql" ]) in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ e) code 2;
    Run.contains e "--trust maybe";
    (* the Postgres default is untouched *)
    let code, o, _ = run_cmd ~cwd:d (exe "sql-tool/nl_sql.exe") (List.filter (fun a -> a <> "--dialect" && a <> "mssql") args @ [ "a.sql" ]) in
    Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ o) code 0;
    Run.contains o "from pg_catalog.pg_type")
