(* the Sql prelude interface, the wire hooks on Instant/Date/Decimal/Req, and the emitter's nl_rt.sql
   library plumbing. Static only: nothing here connects. *)

let show = String.concat ","
let codes = Testlib.codes
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false

let query_prelude =
  "(type in (record (a : int) (b : Req.text)))\n\
   (fn in-to-sql ((x : in)) : (list (tuple string Sql.value)) [(tuple \"a\" (Sql.of-int (. x a))) (tuple \"b\" (Sql.of-req-text (. x b)))])\n\
   (val q : (Sql.query in unit Sql.read) (Sql.read-query \"select @a, @b\" in-to-sql Sql.no-rows))\n"

let fetcher =
  query_prelude
  ^ "(fn go ((c : (Sql.conn Sql.ro))) : string (borrow c)\n\
    \  (match (Sql.fetch c q {a 1 b (Req.of-string \"x\")})\n\
    \    ((Ok r) \"ok\")\n\
    \    ((Error (Sql.Connection m)) m)\n\
    \    ((Error e) \"other\")))\n"

let writer =
  query_prelude
  ^ "(val w : (Sql.query in unit (Sql.write Sql.any-conflict)) (Sql.write-query \"insert into t values (@a, @b)\" in-to-sql Sql.no-rows Sql.any-conflict-of-sql))\n\
     (fn go ((c : (Sql.conn Sql.ro))) : unit (lint-allow sql-blind-write \"fixture\") (borrow c)\n\
    \  (match (Sql.exec c w {a 1 b (Req.of-string \"x\")}) (_ ())))\n"

let init () =
  Run.register "sql-nl: prelude loads" (fun () ->
    let src = match List.assoc_opt "Sql" Nl.Nli.prelude_files with Some s -> s | None -> failwith "no prelude Sql" in
    List.iter (fun n -> if not (has src ("(val " ^ n ^ " ")) then failwith ("missing val " ^ n)) [ "read-query"; "exec"; "make-config" ]);

  Run.register "sql-nl: types check" (fun () -> Run.eq ~show (codes fetcher) []);

  Run.register "sql-nl: exec needs rw" (fun () ->
    Run.eq ~show (codes writer) [ "type/mismatch" ];
    let rw = Str.global_replace (Str.regexp_string "Sql.ro") "Sql.rw" writer in
    Run.eq ~show (codes rw) []);

  Run.register "sql-nl: emit libraries" (fun () ->
    let f = Testlib.tast_file ~name:"t" fetcher in
    (match Nl.Emit_file.findlib_requires f with
    | Ok l -> if not (List.mem "nl_rt.sql" l) then failwith ("requires: " ^ show l)
    | Error _ -> failwith "requires");
    let tbl = Lazy.force Nl.Emit_file.library_table in
    Run.eq ~show:Fun.id (List.assoc "pgx" tbl) "pgx";
    Run.eq ~show:Fun.id (List.assoc "pgx_unix" tbl) "pgx_unix";
    Run.eq ~show:Fun.id (Nl.Emit_file.lib_of_symbol "Nl_rt_sql.fetch") "nl_rt.sql";
    Run.eq ~show:Fun.id (Nl.Emit_file.lib_of_symbol "Nl_rt_eio.net") "nl_rt.eio";
    Run.eq ~show:Fun.id (Nl.Emit_file.lib_of_symbol "Nl_rt.Sql.value") "nl_rt";
    Run.eq ~show (Nl.Emit_file.libraries_of_symbols [ "Nl_rt_sql.fetch" ]) [ "nl_rt.sql" ]);

  Run.register "sql-nl: core page" (fun () ->
    Run.eq ~show:Fun.id (Digestif.SHA256.(to_hex (digest_string Nl.Vocab_core.text)))
      "33a3a6f12cba0ee213b4d61a37fbefc3d42b36224a574f6f6c4cf75f6890d09c");

  Run.register "sql-nl: hooks named" (fun () ->
    let page = Yojson.Safe.to_string (Nl.Tools.bindings_json ()) in
    List.iter (fun n -> if not (has page n) then failwith ("vocab lacks " ^ n)) [ "Instant.t-to-sql"; "Decimal.cents-of-sql"; "Sql.read-query" ]);

  (* the environment phantom over Deploy.settings, as Sql.ro/rw over conn.
     A (settings prod) is minted only by prod-settings or no-prod; the table takes each environment by its label *)
  let mint env = Printf.sprintf "(Deploy.%s-settings ~host:\"h\" ~port:1 ~database:\"d\" ~user:\"u\" ~password_env:\"P\")" env in
  let table ?(dev = mint "dev") ?(test = mint "test") ?(staging = "Deploy.no-staging") ?(prod = mint "prod") () =
    Printf.sprintf "(val t : Deploy.table (Deploy.table ~dev:%s ~test:%s ~staging:%s ~prod:%s))\n" dev test staging prod
  in
  Run.register "sql-nl: deploy table types check" (fun () -> Run.eq ~show (codes (table ())) []);
  (* config-of takes a settings of any environment (the phantom is free in the argument only) *)
  Run.register "sql-nl: deploy config-of over (settings prod) and over any e" (fun () ->
    Run.eq ~show
      (codes
         (Printf.sprintf
            "(val p : (Deploy.settings Deploy.prod) %s)\n\
             (fn c ((env : Eio.env)) : (result Sql.config Deploy.error) (Sql.config-of env p))\n\
             (fn m ((env : Eio.env)) : (result Mssql.config Deploy.error) (Mssql.config-of env ~tls:Mssql.Required ~trust:Mssql.Ca-bundle p))\n"
            (mint "prod")))
      [];
    Run.eq ~show
      (codes
         "(fn c ((env : Eio.env) (s : (Deploy.settings e))) : (result Sql.config Deploy.error) (Sql.config-of env s))\n\
          (fn d ((env : Eio.env)) : (result Sql.config Deploy.error) (c env Deploy.no-dev))\n")
      [];
    (* the result is a Sql.config, not a Mssql.config *)
    Run.eq ~show
      (codes "(fn c ((env : Eio.env) (s : (Deploy.settings e))) : (result Mssql.config Deploy.error) (Sql.config-of env s))\n")
      [ "type/mismatch" ]);
  Run.register "sql-nl: deploy table missing ~prod is a type error" (fun () ->
    let src = Printf.sprintf "(val t : Deploy.table (Deploy.table ~dev:%s ~test:%s ~staging:Deploy.no-staging))\n" (mint "dev") (mint "test") in
    Run.eq ~show (codes src) [ "type/mismatch" ]);
  Run.register "sql-nl: deploy (settings dev) in the ~test slot is type/mismatch" (fun () ->
    let src = Printf.sprintf "(val d : (Deploy.settings Deploy.dev) %s)\n" (mint "dev") ^ table ~test:"d" () in
    Run.eq ~show (codes src) [ "type/mismatch" ];
    Run.eq ~show (codes (table ~prod:"Deploy.no-dev" ())) [ "type/mismatch" ];
    Run.eq ~show (codes (table ~prod:(mint "staging") ())) [ "type/mismatch" ];
    Run.eq ~show (codes (table ~prod:"Deploy.no-prod" ())) []);
  Run.register "sql-nl: deploy (settings dev) where (settings prod) is expected is type/mismatch" (fun () ->
    Run.eq ~show (codes (Printf.sprintf "(val p : (Deploy.settings Deploy.prod) %s)\n" (mint "dev"))) [ "type/mismatch" ];
    Run.eq ~show (codes "(val p : (Deploy.settings Deploy.prod) Deploy.no-test)\n") [ "type/mismatch" ];
    Run.eq ~show (codes (Printf.sprintf "(val p : (Deploy.settings Deploy.prod) %s)\n" (mint "prod"))) []);
  Run.register "sql-nl: deploy the Prod arm's payload is (settings prod)" (fun () ->
    let src arm =
      "(fn need-prod ((s : (Deploy.settings Deploy.prod))) : string (Deploy.host s))\n\
       (fn pick ((sel : Deploy.selected)) : string\n\
      \  (match sel\n\
      \    ((Deploy.Dev s) " ^ (if arm = "Dev" then "(need-prod s)" else "(Deploy.host s)") ^ ")\n\
      \    ((Deploy.Test s) (Deploy.database s))\n\
      \    ((Deploy.Staging s) (Deploy.user s))\n\
      \    ((Deploy.Prod s) " ^ (if arm = "Prod" then "(need-prod s)" else "(Deploy.password-env s)") ^ ")))\n"
    in
    Run.eq ~show (codes (src "Prod")) [];
    Run.eq ~show (codes (src "Dev")) [ "type/mismatch" ];
    (* a match without the Prod arm is not exhaustive: the production arm is always written *)
    Run.eq ~show (codes "(fn pick ((sel : Deploy.selected)) : string (match sel ((Deploy.Dev s) \"d\") ((Deploy.Test s) \"t\") ((Deploy.Staging s) \"s\")))\n") [ "total/nonexhaustive" ])

(* the Sql_check pass, the Sql type/mismatch hints, non-comparable
   handles, refused derivers and the Once gate for a prelude once type. Each source is checked through
   the driver (refinement off). *)

let posts_in =
  "(type posts-in (record (post : int) (author : string) (limit : int (lint-allow unrefined-int \"test\"))\n\
  \  (admin : int (key \"session.role\"))))\n\
   (fn posts-in-to-sql ((x : posts-in)) : (list (tuple string Sql.value))\n\
  \  [(tuple \"post\" (Sql.of-int (. x post))) (tuple \"author\" (Sql.of-string (. x author)))\n\
  \   (tuple \"limit\" (Sql.of-int (. x limit))) (tuple \"session.role\" (Sql.of-int (. x admin)))])\n"

let blog = "select * from posts where id = @post and author = @author and owner = @session.role limit @limit"

(* a read query over [posts-in] with text [t] (written as nl source, quotes included) *)
let p_of params = if params = "Sql.no-params" then "unit" else "posts-in"
let read_q ?(params = "posts-in-to-sql") t =
  posts_in ^ Printf.sprintf "(val q : (Sql.query %s unit Sql.read) (Sql.read-query %s %s Sql.no-rows))\n" (p_of params) t params
let write_q ?(params = "posts-in-to-sql") t =
  posts_in
  ^ Printf.sprintf "(val q : (Sql.query %s unit (Sql.write Sql.any-conflict)) (Sql.write-query %s %s Sql.no-rows Sql.any-conflict-of-sql))\n"
      (p_of params) t params
let lit s = "\"" ^ String.escaped s ^ "\""

let mismatch_hints src =
  List.concat_map
    (fun (d : Nl.Diag.t) -> if d.code = "type/mismatch" then List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes else [])
    (Testlib.diags src)

let hinted src needle =
  let hs = mismatch_hints src in
  if not (List.exists (fun h -> has h needle) hs) then failwith ("no hint with " ^ needle ^ " in: " ^ String.concat " | " hs)

let init_check () =
  Run.register "sql-check: non-literal" (fun () ->
    Run.eq ~show (codes (posts_in ^ "(val q : (Sql.query unit unit Sql.read) (let ((t \"select 1\")) (Sql.read-query t Sql.no-params Sql.no-rows)))\n")) [ "sql/non-literal" ];
    Run.eq ~show
      (codes (posts_in ^ "(val q : (Sql.query unit unit Sql.read) (Sql.read-query (String.concat \"\" [\"a\"]) Sql.no-params Sql.no-rows))\n"))
      [ "sql/non-literal" ];
    Run.eq ~show (codes (posts_in ^ "(fn mk ((t : string)) : (Sql.query unit unit Sql.read) (Sql.read-query t Sql.no-params Sql.no-rows))\n")) [ "sql/non-literal" ];
    let d = List.hd (Testlib.diags (posts_in ^ "(fn mk ((t : string)) : (Sql.query unit unit Sql.read) (Sql.read-query t Sql.no-params Sql.no-rows))\n")) in
    Run.eq ~show:Fun.id d.message
      "the query text must be a string literal: `Sql.read-query`/`write-query` read it at compile time");

  Run.register "sql-check: partial application and bare reference" (fun () ->
    let id_to_sql = "(fn id-to-sql ((x : int)) : (list (tuple string Sql.value)) [(tuple \"x\" (Sql.of-int x))])\n" in
    let partial_msg = "apply `Sql.read-query` to its text, params and rows in one call" in
    let nested =
      id_to_sql ^ "(val q : (Sql.query int unit Sql.read) ((Sql.read-query \"select * from posts where nope = @zzz\") id-to-sql Sql.no-rows))\n"
    in
    Run.eq ~show (codes nested) [ "sql/non-literal" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags nested)).message partial_msg;
    let closure = "(val q : (Sql.query unit unit Sql.read) (let ((q (Sql.read-query \"select 1\"))) (q Sql.no-params Sql.no-rows)))\n" in
    Run.eq ~show (codes closure) [ "sql/non-literal" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags closure)).message partial_msg;
    let wpartial =
      "(val q : (Sql.query unit unit (Sql.write Sql.any-conflict)) ((Sql.write-query \"delete from t\" Sql.no-params Sql.no-rows) Sql.any-conflict-of-sql))\n"
    in
    Run.eq ~show (codes wpartial) [ "sql/non-literal" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags wpartial)).message
      "apply `Sql.write-query` to its text, params, rows and conflicts in one call";
    let bare = "(val q : (Sql.query unit unit Sql.read) (let ((f Sql.read-query)) (f \"select 1\" Sql.no-params Sql.no-rows)))\n" in
    Run.eq ~show (codes bare) [ "sql/non-literal" ];
    (* a parameter default naming the constructor is a value use *)
    Run.eq ~show
      (codes
         "(fn mk ((t : string) (?c : (-> string (Sql.params unit) (Sql.rows unit) (Sql.query unit unit Sql.read)) = Sql.read-query) (u : unit)) : (Sql.query unit unit Sql.read) (c t Sql.no-params Sql.no-rows))\n")
      [ "sql/non-literal" ];
    (* fully applied: no diagnostic *)
    Run.eq ~show (codes (read_q ~params:"Sql.no-params" (lit "select 1"))) [];
    Run.eq ~show (codes (write_q ~params:"Sql.no-params" (lit "delete from t"))) []);

  Run.register "sql-check: records of a module and of an import" (fun () ->
    let in_module =
      "(module M (type pin (record (post : int) (who : string (key \"author.name\")))))\n\
       (fn enc ((x : M.pin)) : (list (tuple string Sql.value)) [])\n"
    in
    let q t = in_module ^ Printf.sprintf "(val q : (Sql.query M.pin unit Sql.read) (Sql.read-query %s enc Sql.no-rows))\n" (lit t) in
    Run.eq ~show (codes (q "select @post, @author.name")) [];
    Run.eq ~show (codes (q "select @post, @who")) [ "sql/param-missing"; "sql/param-unreferenced" ];
    let nli =
      "(type pin (record (post : int) (author : string)))\n\
       (type kin (record (pid : int) (who : string (key \"author.name\"))))\n"
    in
    let with_nli src =
      let d = Testlib.temp_dir "nl-sql" "" in
      Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc nli);
      let ds = snd (Testlib.run ~file:(Filename.concat d "t.nl") ("(import X (ocaml \"x.nli\"))\n" ^ src)) in
      List.map Nl.Diag.code (List.filter (fun (d : Nl.Diag.t) -> not (List.mem d.code Testlib.gate_codes)) (Nl.Diag.sort ds))
    in
    (* the encoders read no field: the pass checks the record's declaration, not the encoder *)
    let imp ty t =
      Printf.sprintf
        "(fn enc ((x : %s)) : (list (tuple string Sql.value)) [])\n\
         (val q : (Sql.query %s unit Sql.read) (Sql.read-query %s enc Sql.no-rows))\n" ty ty (lit t)
    in
    Run.eq ~show (with_nli (imp "X.pin" "select @post, @author")) [];
    Run.eq ~show (with_nli (imp "X.pin" "select @post")) [ "sql/param-unreferenced" ];
    Run.eq ~show (with_nli (imp "X.kin" "select @pid, @author.name")) [];
    Run.eq ~show (with_nli (imp "X.kin" "select @pid, @who")) [ "sql/param-missing"; "sql/param-unreferenced" ]);

  Run.register "sql-check: no-count" (fun () ->
    let wq t = "(Sql.write-query " ^ lit t ^ " Sql.no-params Sql.no-rows Sql.any-conflict-of-sql)" in
    let qty = "(Sql.query unit unit (Sql.write Sql.any-conflict))" in
    let go q = "(fn go ((c : (Sql.conn Sql.rw))) : unit (borrow c) (match (Sql.exec-count c " ^ q ^ " ()) (_ ())))\n" in
    let inline t = go (wq t) in
    let top t = "(val q : " ^ qty ^ " " ^ wq t ^ ")\n" ^ go "q" in
    Run.eq ~show (codes (inline "insert into t values (1) returning id")) [ "sql/no-count" ];
    Run.eq ~show (codes (top "create table t (a int)")) [ "sql/no-count" ];
    Run.eq ~show (codes (inline "delete from t")) [];
    Run.eq ~show (codes (top "with w as (select 1) update t set a = 1")) [];
    Run.eq ~show (codes ("(fn go ((c : (Sql.conn Sql.rw)) (q : " ^ qty ^ ")) : unit (borrow c) (match (Sql.exec-count c q ()) (_ ())))\n")) [];
    let d = List.hd (Testlib.diags (top "select 1")) in
    Run.eq ~show:Fun.id d.message "`exec-count` needs a bare insert/update/delete/merge; this statement's tag carries no row count";
    if String.length d.message > 160 then failwith "message over 160 bytes");

  Run.register "nli: exec-count signature prints with borrow" (fun () ->
    let src = match List.assoc_opt "Sql" Nl.Nli.prelude_files with Some s -> s | None -> failwith "no prelude Sql" in
    if not (has src "(val exec-count : (-> (c : (conn rw)) (query p unit (write c2)) p (Outcome.t int (write-error c2))) (shim \"Nl_rt_sql.exec_count\") (borrow c))") then
      failwith "exec-count signature");

  Run.register "sql-check: empty-text" (fun () ->
    Run.eq ~show (codes (read_q ~params:"Sql.no-params" (lit ""))) [ "sql/empty-text" ];
    Run.eq ~show (codes (read_q ~params:"Sql.no-params" (lit "  \n\t "))) [ "sql/empty-text" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags (read_q ~params:"Sql.no-params" (lit "")))).message "the query text is empty");

  Run.register "sql-check: params-not-record" (fun () ->
    let src =
      posts_in
      ^ "(fn int-to-sql ((x : int)) : (list (tuple string Sql.value)) [(tuple \"x\" (Sql.of-int x))])\n\
         (val q : (Sql.query int unit Sql.read) (Sql.read-query \"select @x\" int-to-sql Sql.no-rows))\n"
    in
    Run.eq ~show (codes src) [ "sql/params-not-record" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message
      "`int` is not a record type: a query's parameters are a record of the file (or `Sql.no-params`)");

  Run.register "sql-check: param-missing" (fun () ->
    let src = read_q (lit (blog ^ " and x = @postid")) in
    Run.eq ~show (codes src) [ "sql/param-missing" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "`@postid` is not a field of `posts-in`";
    Run.eq ~show (codes (read_q ~params:"Sql.no-params" (lit "select @post"))) [ "sql/param-missing" ]);

  Run.register "sql-check: param-unreferenced" (fun () ->
    let src = read_q (lit "select * from posts where id = @post and author = @author and owner = @session.role") in
    Run.eq ~show (codes src) [ "sql/param-unreferenced" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "field `limit` of `posts-in` is not a `@limit` in the query";
    (* the keyed field: its wire name is the key, not the field name *)
    let src = read_q (lit "select * from posts where id = @post and author = @author and x = @admin limit @limit") in
    Run.eq ~show (codes src) [ "sql/param-missing"; "sql/param-unreferenced" ];
    Run.eq ~show:Fun.id (List.nth (Testlib.diags src) 1).message
      "field `admin` of `posts-in` is not a `@session.role` in the query");

  Run.register "sql-check: bad-placeholder" (fun () ->
    let src = read_q ~params:"Sql.no-params" (lit "select * from posts where id = $1") in
    Run.eq ~show (codes src) [ "sql/bad-placeholder" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "`$1` is positional: nl binds by name, write `@name`";
    (* the lexer names the positional: one in a string or a comment is not it *)
    let src = read_q ~params:"Sql.no-params" (lit "select '$9' -- $8\n from posts where id = $12") in
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "`$12` is positional: nl binds by name, write `@name`");

  Run.register "sql-check: mode-mismatch" (fun () ->
    let src = read_q ~params:"Sql.no-params" (lit "insert into posts (id) values (1)") in
    Run.eq ~show (codes src) [ "sql/mode-mismatch" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "`insert` in a read query: use `Sql.write-query`, or remove the write";
    (* a CTE hides the delete behind a select *)
    let cte = read_q ~params:"Sql.no-params" (lit "with gone as (delete from posts where id = 1 returning id) select id from gone") in
    Run.eq ~show (codes cte) [ "sql/mode-mismatch" ];
    (* a row lock is a read; a write query may write *)
    Run.eq ~show (codes (read_q ~params:"Sql.no-params" (lit "select id from posts for update"))) [];
    Run.eq ~show (codes (write_q ~params:"Sql.no-params" (lit "delete from posts where id = 1"))) []);

  (* a read is an allow-list of heads; transaction control, session state and select ... into are not reads *)
  Run.register "sql-check: read allow-list" (fun () ->
    List.iter
      (fun t ->
        let src = read_q ~params:"Sql.no-params" (lit t) in
        Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes src) [ "sql/mode-mismatch" ];
        let m = (List.hd (Testlib.diags src)).message in
        if String.length m > 160 then failwith (Printf.sprintf "%d bytes: %s" (String.length m) m))
      [ "begin"; "commit"; "rollback"; "set default_transaction_read_only = off"; "reset all"; "discard all"; "notify c";
        "listen c"; "prepare p as select 1"; "execute p"; "deallocate p"; "savepoint s"; "select * into stolen from accounts";
        "explain analyze delete from posts"; "with x as (select 1) insert into posts select * from x" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags (read_q ~params:"Sql.no-params" (lit "begin")))).message
      "`begin` is not a read statement; a read is select/values/table/show/explain or a with ending in one";
    List.iter
      (fun t -> Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes (read_q ~params:"Sql.no-params" (lit t))) [])
      [ "with x as (select 1 as a) select a from x"; "explain delete from posts"; "show search_path"; "values (1)"; "table posts" ]);

  (* an @name glued to an operator character changes the operator ([<@b] is [<] then [@b]) *)
  Run.register "sql-check: operator-adjacent placeholder" (fun () ->
    let q t = posts_in ^ Printf.sprintf "(val q : (Sql.query posts-in unit Sql.read) (Sql.read-query %s posts-in-to-sql Sql.no-rows))\n" (lit t) in
    let tail = " and id = @post and author = @author and owner = @session.role limit @limit" in
    List.iter
      (fun t ->
        let src = q ("select * from posts where tsv " ^ t ^ tail) in
        Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes src) [ "sql/bad-placeholder" ];
        Run.contains (List.hd (Testlib.diags src)).message "put a space between the operator and @")
      [ "@@@author"; "<@@author"; "@>@author" ];
    Run.eq ~show (codes (q ("select * from posts where tags<@@author" ^ tail))) [ "sql/bad-placeholder" ];
    (* a space, a paren or a comma before the @ keeps it a placeholder; @@ followed by a space stays an operator *)
    List.iter
      (fun t -> Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes (q ("select * from posts where " ^ t ^ tail))) [])
      [ "tsv @@ @author::tsquery"; "tags <@ @author::text[]"; "f(@author)"; "g(1,@author)" ]);

  Run.register "sql-check: clean" (fun () ->
    Run.eq ~show (codes (read_q (lit blog))) [];
    Run.eq ~show (codes (read_q (lit (blog ^ " offset @limit")))) [];
    Run.eq ~show (codes (posts_in ^ "(val q : (Sql.query unit unit Sql.read) (Sql.read-query \"select 1\" Sql.no-params Sql.no-rows))\n")) []);

  Run.register "sql-check: message length" (fun () ->
    let long = String.make 200 'p' in
    let src = read_q (lit (blog ^ " and @" ^ long)) in
    Run.eq ~show (codes src) [ "sql/param-missing" ];
    let d = List.hd (Testlib.diags src) in
    if String.length d.message > 160 then failwith (Printf.sprintf "%d bytes" (String.length d.message));
    if not (has d.message "is not a field of `posts-in`") then failwith d.message;
    let rec_long = String.make 200 'r' in
    let src =
      Printf.sprintf
        "(type %s (record (a : int)))\n(fn enc ((x : %s)) : (list (tuple string Sql.value)) [(tuple \"a\" (Sql.of-int (. x a)))])\n(val q : (Sql.query %s unit Sql.read) (Sql.read-query \"select @%s\" enc Sql.no-rows))\n"
        rec_long rec_long rec_long long
    in
    List.iter
      (fun (d : Nl.Diag.t) ->
        if String.length d.message > 160 then failwith (Printf.sprintf "%s: %d bytes" d.code (String.length d.message)))
      (Testlib.diags src);
    Run.eq ~show (codes src) [ "sql/param-missing"; "sql/param-unreferenced" ]);

  Run.register "sql-check: refused fixtures" (fun () ->
    List.iter
      (fun c ->
        let path = "nl/tests/unit/sql/refused-" ^ c ^ ".nl" in
        let src = Run.read path in
        Run.eq ~show:(fun l -> path ^ ": " ^ show l) (List.map Nl.Diag.code (Testlib.diags_all src)) [ "sql/" ^ c ])
      [ "non-literal"; "param-missing"; "param-unreferenced"; "mode-mismatch"; "bad-placeholder"; "params-not-record"; "empty-text" ]);

  Run.register "sql-check: gate" (fun () ->
    let f = Testlib.tast_file ~name:"t" (read_q (lit blog)) in
    Run.eq (Nl.Sql_check.mentions f) true;
    let g = Testlib.tast_file ~name:"t" "(fn f ((x : int)) : int (+ x 1))" in
    Run.eq (Nl.Sql_check.mentions g) false;
    Run.eq ~show (List.map Nl.Diag.code (Nl.Sql_check.check_file g)) [])

let conn_rw = "(fn go ((c : (Sql.conn Sql.rw)) (q : (Sql.query unit unit Sql.read))) : unit (match (Sql.exec c q ()) (_ ())))\n"

let init_hints () =
  Run.register "sql-hint: exec on a read-only connection" (fun () ->
    hinted
      "(fn go ((c : (Sql.conn Sql.ro)) (q : (Sql.query unit unit (Sql.write Sql.any-conflict)))) : unit (match (Sql.exec c q ()) (_ ())))\n"
      "read-write connection");
  Run.register "sql-hint: exec with a read query" (fun () -> hinted conn_rw "`Sql.fetch` runs read queries");
  Run.register "sql-hint: string for a query" (fun () ->
    hinted "(fn s ((x : string)) : (Sql.query unit unit Sql.read) x)\n" "built from a string literal");
  Run.register "sql-hint: two conflict types" (fun () ->
    hinted
      "(type c1 (| C1)) (type c2 (| C2))\n\
       (fn s ((x : (Sql.query unit unit (Sql.write c1)))) : (Sql.query unit unit (Sql.write c2)) x)\n"
      "own `Conflict` arm");
  Run.register "sql-hint: every hint fits" (fun () ->
    List.iter
      (fun h -> if String.length h > 160 then failwith h)
      (mismatch_hints conn_rw @ mismatch_hints "(fn s ((x : string)) : (Sql.query unit unit Sql.read) x)\n"))

let init_cmp () =
  Run.register "sql-cmp: queries" (fun () ->
    let src = "(fn e ((a : (Sql.query unit unit Sql.read)) (b : (Sql.query unit unit Sql.read))) : bool (= a b))\n" in
    Run.eq ~show (codes src) [ "type/not-comparable" ];
    let d = List.hd (Testlib.diags src) in
    if not (List.exists (fun (x : Nl.Diag.fix) -> x.title = "compare the decoded rows, not the handles") d.fixes) then
      failwith "hint");
  Run.register "sql-cmp: connections, values, rows, pools" (fun () ->
    List.iter
      (fun t ->
        let src = Printf.sprintf "(fn e ((a : %s) (b : %s)) : bool (= a b))\n" t t in
        Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes src) [ "type/not-comparable" ];
        let d = List.hd (Testlib.diags src) in
        if not (List.exists (fun (x : Nl.Diag.fix) -> x.title = "compare the decoded rows, not the handles") d.fixes) then
          failwith ("hint " ^ t))
      [ "(Sql.conn Sql.rw)"; "Sql.value"; "Sql.row"; "(Sql.pool Sql.ro)" ])

let init_derive () =
  Run.register "sql-derive-refused: query field" (fun () ->
    Run.eq ~show (codes "(type t (record (q : (Sql.query unit unit Sql.read))) (derive show))\n") [ "expand/derive-unsupported" ]);
  Run.register "sql-derive-refused: config field" (fun () ->
    Run.eq ~show (codes "(type t (record (c : Sql.config)) (derive yojson))\n") [ "expand/derive-unsupported" ]);
  Run.register "sql-derive-refused: every handle, every deriver" (fun () ->
    List.iter
      (fun ty ->
        List.iter
          (fun d ->
            let src = Printf.sprintf "(type t (record (x : %s)) (derive %s))\n" ty d in
            if not (List.mem "expand/derive-unsupported" (codes src)) then failwith (ty ^ " " ^ d))
          Nl.Derive_util.deriver_names)
      [ "(Sql.query unit unit Sql.read)"; "(Sql.conn Sql.rw)"; "(Sql.pool Sql.rw)"; "Sql.row"; "Sql.value"; "Sql.config" ])

let init_once () =
  Run.register "sql-once: a prelude once type alone opens the gate" (fun () ->
    let src = "(fn go ((c : (Sql.conn Sql.rw))) : unit (do (Sql.close c) (Sql.close c)))\n" in
    Run.eq ~show (codes src) [ "once/reused" ];
    let f = Testlib.tast_file ~name:"t" "(fn go ((c : (Sql.conn Sql.rw))) : unit (Sql.close c))\n" in
    Run.eq (Nl.Once.mentions f) true;
    Run.eq (Nl.Once.mentions (Testlib.tast_file ~name:"t" "(fn f ((x : int)) : int (+ x 1))")) false);
  Run.register "sql-once: a pooled handle bound by a lambda" (fun () ->
    let src =
      "(fn go ((p : (Sql.pool Sql.rw))) : unit\n\
      \  (match (Sql.with-conn p (lambda ((c : (Sql.conn Sql.rw))) (do (Sql.close c) (Sql.close c) (Ok ())))) (_ ())))\n"
    in
    Run.eq ~show (List.filter (fun c -> c <> "once/dropped") (codes src)) [ "once/reused" ])

(* the derivers sql-params, sql-row and sql-conflict *)
let read1 s =
  match (Nl.Reader.read_string ~file:"t.nl" s).tops with [ t ] -> t.Nl.Sexp.form | _ -> failwith "read1: one form"

let expand s =
  let n = ref 100 in
  Nl.Derive.expand_type ~fresh_mark:(fun () -> incr n; !n) (read1 s)

let dcodes (_, ds) = List.map Nl.Diag.code ds
let fn_names (forms, _) =
  List.filter_map
    (fun (f : Nl.Sexp.t) -> match f.node with List (_, a :: b :: _) when Nl.Sexp.ident_name a = Some "fn" -> Nl.Sexp.ident_name b | _ -> None)
    forms

let in_ty =
  "(type in (record (a : int) (b : Req.text) (c : (option float)) (d : Decimal.cents) (e : Instant.t) (f : bool (key \"is_f\"))) (derive sql-params))"

let init_sql_derive () =
  Run.register "sql-derive: params shape" (fun () ->
    let x = expand in_ty in
    Run.eq ~show (dcodes x) [];
    Run.eq ~show (fn_names x) [ "in-to-sql" ];
    let text = Nl.Sexp.to_string (List.hd (fst x)) in
    List.iter (fun s -> if not (has text s) then failwith ("no " ^ s ^ " in " ^ text))
      [ "(tuple \"is_f\" (Sql.of-bool"; "(Sql.of-req-text"; "(Sql.of-option Sql.of-float"; "(Decimal.cents-to-sql"; "(Instant.t-to-sql";
        ": (list (tuple string Sql.value))" ];
    let src =
      in_ty
      ^ "\n(val names : (list string) (Sql.param-names (Sql.read-query \"select @a, @b, @c, @d, @e, @is_f\" in-to-sql Sql.no-rows)))\n"
    in
    Run.eq ~show (codes src) [];
    (* the static pass sees the derived encoder's record *)
    Run.eq ~show
      (codes (in_ty ^ "\n(val q : (Sql.query in unit Sql.read) (Sql.read-query \"select @a, @b, @c, @d, @e, @f\" in-to-sql Sql.no-rows))\n"))
      [ "sql/param-missing"; "sql/param-unreferenced" ];
    (* a user type is encoded and decoded by its own hooks, named as for Decimal.cents *)
    let hooked =
      "(type st (| Open Shut))\n\
       (fn st-to-sql ((s : st)) : Sql.value (match s (Open (Sql.of-string \"open\")) (Shut (Sql.of-string \"shut\"))))\n\
       (fn st-of-sql ((v : Sql.value)) : (result st string) (match (Sql.to-string? v) ((Some \"open\") (Ok Open)) (_ (Error \"st\"))))\n\
       (type k (record (s : st) (o : (option st))) (derive sql-params sql-row))\n"
    in
    Run.eq ~show (codes hooked) [];
    let items, ds = Nl.Derive.sig_items (read1 "(type t (derive sql-params sql-row))") in
    Run.eq ~show (List.map Nl.Diag.code ds) [];
    Run.eq ~show (List.map Nl.Sexp.to_string items)
      [ "(type t)"; "(val t-to-sql : (-> t (list (tuple string Sql.value))))"; "(val t-sql-types : (list (tuple string Sql.sqltype)))"; "(val t-of-sql : (-> Sql.row (result t Sql.decode-error)))" ]);

  (* sql-params also emits T-sql-types, by wire name in T-to-sql's order *)
  Run.register "sql-derive: sql-types" (fun () ->
    let types_of src =
      let forms, ds = expand src in
      Run.eq ~show (List.map Nl.Diag.code ds) [];
      match forms with [ _; t ] -> Nl.Sexp.to_string t | _ -> failwith "two forms"
    in
    let every =
      "(type all (record (i : int) (b : bool) (f : float) (s : string) (r : Req.text) (c : Decimal.cents) (p : Decimal.pnl)\n\
      \  (bp : Decimal.bp) (tk : Decimal.ticks) (m : Decimal.micros) (at : Instant.t) (d : Date.t) (oi : (option int))\n\
      \  (os : (option string) (key \"o_s\")) (od : (option Date.t))) (derive sql-params))"
    in
    Run.eq ~show:Fun.id (types_of every)
      "(val all-sql-types : (list (tuple string Sql.sqltype)) [(tuple \"i\" (Sql.Int Sql.I8)) (tuple \"b\" Sql.Bit) \
       (tuple \"f\" (Sql.Float Sql.F8)) (tuple \"s\" (Sql.Nvarchar None)) (tuple \"r\" (Sql.Nvarchar None)) \
       (tuple \"c\" (Sql.Decimal 19 2)) (tuple \"p\" (Sql.Decimal 19 2)) (tuple \"bp\" (Sql.Decimal 19 4)) \
       (tuple \"tk\" (Sql.Decimal 19 4)) (tuple \"m\" (Sql.Decimal 19 6)) (tuple \"at\" (Sql.Datetimeoffset 6)) \
       (tuple \"d\" Sql.Date) (tuple \"oi\" (Sql.Int Sql.I8)) (tuple \"o_s\" (Sql.Nvarchar None)) (tuple \"od\" Sql.Date)])";
    (* the wire names are T-to-sql's, (key ..) included *)
    Run.eq ~show:Fun.id (types_of "(type k (record (a : int) (f : bool (key \"is_f\"))) (derive sql-params))")
      "(val k-sql-types : (list (tuple string Sql.sqltype)) [(tuple \"a\" (Sql.Int Sql.I8)) (tuple \"is_f\" Sql.Bit)])";
    (* a type with no row is Unsupported, not refused here *)
    Run.eq ~show:Fun.id
      (types_of "(type k (record (s : st) (o : (option st)) (w : Date.weekday)) (derive sql-params))")
      "(val k-sql-types : (list (tuple string Sql.sqltype)) [(tuple \"s\" (Sql.Unsupported \"st\")) (tuple \"o\" (Sql.Unsupported \"st\")) (tuple \"w\" (Sql.Unsupported \"Date.weekday\"))])";
    (* sqltype_of peels one option level, so a nested option is Unsupported by its inner
       text; sql-params itself refuses the field first (`NULL`, under sql-derive: refused), so no list carries it *)
    Run.eq ~show:Fun.id
      (Nl.Sexp.to_string (Nl.Derive_sql.sqltype_of (read1 "(option (option int))")))
      "(Sql.Unsupported \"(option int)\")";
    (* the PG refusals stay the deriver's: a collection or a hookless prelude type is not a column at all *)
    List.iter
      (fun ty -> Run.eq ~show (dcodes (expand (Printf.sprintf "(type k (record (x : %s)) (derive sql-params))" ty))) [ "expand/derive-unsupported" ])
      [ "(list int)"; "Html.t" ];
    (* the val type-checks, and an Mssql constructor reads it: Unsupported is sql/unsupported-type there *)
    Run.eq ~show (codes (every ^ "\n")) [];
    let hooked =
      "(type st (| Open Shut))\n\
       (fn st-to-sql ((s : st)) : Sql.value (match s (Open (Sql.of-string \"open\")) (Shut (Sql.of-string \"shut\"))))\n\
       (type k (record (s : st) (n : int)) (derive sql-params))\n\
       (val q : (Mssql.query k unit (Sql.write Sql.any-conflict))\n\
      \  (Mssql.write-query \"update t set a = @s where n = @n\" k-to-sql k-sql-types Sql.no-rows Sql.any-conflict-of-sql))\n"
    in
    Run.eq ~show (codes hooked) [ "sql/unsupported-type" ];
    let clean =
      "(type k (record (s : string) (n : int)) (derive sql-params))\n\
       (val q : (Mssql.query k unit (Sql.write Sql.any-conflict))\n\
      \  (Mssql.write-query \"update t set a = @s where n = @n\" k-to-sql k-sql-types Sql.no-rows Sql.any-conflict-of-sql))\n"
    in
    Run.eq ~show (codes clean) []);

  Run.register "sql-derive: run (params, row ok/null/missing/bad, conflict)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = Filename.concat root "nl/tests/unit/prelude/sql-derive.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    if not (has out {|"passed":15|}) then failwith out;
    if not (has out {|"failed":0|}) then failwith out);

  Run.register "sql-derive: row and conflict shapes" (fun () ->
    let x = expand "(type r (record (id : int) (name : (option string)) (price : Decimal.cents)) (derive sql-row))" in
    Run.eq ~show (dcodes x) [];
    Run.eq ~show (fn_names x) [ "r-of-sql" ];
    let text = Nl.Sexp.to_string (List.hd (fst x)) in
    List.iter (fun s -> if not (has text s) then failwith ("no " ^ s ^ " in " ^ text))
      [ "(Sql.column? row#101 \"price\")"; "(Sql.Missing-column \"id\")"; "(Sql.Null-column \"id\")"; "(Decimal.cents-of-sql";
        ": (result r Sql.decode-error)" ];
    let x = expand "(type c (| (Orders-pkey (key \"orders_pkey\")) Orders-invoice-key) (derive sql-conflict))" in
    Run.eq ~show (dcodes x) [];
    Run.eq ~show (fn_names x) [ "c-of-sql" ];
    let text = Nl.Sexp.to_string (List.hd (fst x)) in
    List.iter (fun s -> if not (has text s) then failwith ("no " ^ s ^ " in " ^ text))
      [ "(\"orders_pkey\" (Some Orders-pkey))"; "(\"orders_invoice_key\" (Some Orders-invoice-key))"; "(_ None)"; ": (option c)" ]);

  (* two parameter fields with one wire name: the second would never be bound *)
  Run.register "sql-derive: params duplicate key" (fun () ->
    let _, ds = expand "(type t (record (a : int (key \"x\")) (b : int (key \"x\"))) (derive sql-params))" in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "expand/derive-key-dup" ];
    Run.eq ~show:Fun.id (List.hd ds).message "fields a and b of t have the same wire name \"x\"";
    let _, ds = expand "(type t (record (x : int) (b : int (key \"x\"))) (derive sql-params))" in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "expand/derive-key-dup" ];
    let _, ds = expand "(type t (record (a : int (key \"x\")) (b : int)) (derive sql-params))" in
    Run.eq ~show (List.map Nl.Diag.code ds) []);

  Run.register "sql-derive: refused" (fun () ->
    let refused src why =
      let _, ds = expand src in
      Run.eq ~show (List.map Nl.Diag.code ds) [ "expand/derive-unsupported" ];
      let m = (List.hd ds).message in
      if not (has m why) then failwith m;
      if String.length m > 160 then failwith ("long: " ^ m)
    in
    List.iter
      (fun d ->
        refused (Printf.sprintf "(type t (record (p : Secret.t)) (derive %s))" d) "`Secret.t` has no SQL encoding";
        refused (Printf.sprintf "(type t (record (p : (list int))) (derive %s))" d) "cast an array in SQL or encode it as text";
        refused (Printf.sprintf "(type t (record (p : (array int))) (derive %s))" d) "cast an array in SQL or encode it as text";
        refused (Printf.sprintf "(type t (record (p : (Hashtbl.t string int))) (derive %s))" d) "cast an array in SQL or encode it as text";
        refused (Printf.sprintf "(type t (record (mutable p : int)) (derive %s))" d) "mutable";
        refused (Printf.sprintf "(type t (record (p : (Datetime.t Tz.utc))) (derive %s))" d) "a view is not data";
        refused (Printf.sprintf "(type t (record (p : (Tz.t Tz.zoned))) (derive %s))" d) "store the zone name";
        refused (Printf.sprintf "(type t (record (p : Eio.Mono.stamp)) (derive %s))" d) "a monotonic stamp is process-local";
        refused (Printf.sprintf "(type t (record (p : Sql.value)) (derive %s))" d) "a value is wire data";
        refused (Printf.sprintf "(type t (record (p : Sql.decode-error)) (derive %s))" d) "`Sql.decode-error`";
        refused (Printf.sprintf "(type t (record (p : (option (option int)))) (derive %s))" d) "NULL";
        refused (Printf.sprintf "(type t (| A B) (derive %s))" d) "on a record")
      [ "sql-params"; "sql-row" ];
    refused "(type t (record (p : Req.text)) (derive sql-row))" "a column is not request text";
    refused (Printf.sprintf "(type t (record (%s : Sql.config)) (derive sql-params))" (String.make 90 'p')) "`Sql.config` holds";
    refused "(type t (record (p : (tuple int int))) (derive sql-row))" "a column is one value";
    List.iter (fun ty -> refused (Printf.sprintf "(type t (record (p : %s)) (derive sql-params))" ty) "has no -to-sql/-of-sql hook")
      [ "Html.t"; "Url.t"; "Idem.key"; "Duration.t"; "Outcome.t" ];
    List.iter
      (fun a -> refused (Printf.sprintf "(type t (record (p : (option Decimal.%s))) (derive sql-params))" a) "nullable scaled money")
      [ "cents"; "pnl"; "ticks"; "micros"; "bp" ];
    (* sql-row takes them, and the derived decoder is refinement-clean *)
    Run.eq ~show
      (Testlib.refine_codes
         "(type t (record (a : (option Decimal.cents)) (b : (option Decimal.pnl)) (c : (option Decimal.ticks)) (d : (option Decimal.micros)) (e : (option Decimal.bp)) (n : Decimal.cents)) (derive sql-row))\n")
      [];
    refused "(type (t a) (record (p : a)) (derive sql-row))" "without type parameters";
    refused "(type t (record (p : int (opaque))) (derive sql-params))" "binds every field";
    refused "(type t (| (C int) D) (derive sql-conflict))" "constructor C has a payload";
    refused "(type t (record (p : int)) (derive sql-conflict))" "on a variant";
    List.iter (fun d -> refused (Printf.sprintf "(type t (record (p : Secret.t)) (derive %s))" d) "`Secret.t`") [ "show"; "yojson" ];
    let _, ds = expand "(type c (| (A (key \"a\")) (B (key \"a\"))) (derive sql-conflict))" in
    Run.eq ~show (List.map Nl.Diag.code ds) [ "expand/derive-key-dup" ];
    (* an opaque field with a default is not read by sql-row *)
    Run.eq ~show (dcodes (expand "(type t (record (p : int) (s : Secret.t (opaque) (default (Secret.of-string \"x\")))) (derive sql-row))")) [];
    Run.eq ~show (dcodes (expand "(type t (record (p : int) (s : int (opaque))) (derive sql-row))")) [ "expand/derive-attr" ]);

  Run.register "sql-derive: deriver names" (fun () ->
    List.iter
      (fun d -> if not (List.mem d Nl.Derive_util.deriver_names) then failwith d)
      [ "sql-params"; "sql-row"; "sql-conflict" ];
    List.iter (fun d -> if List.mem_assoc d Nl.Derive.all then () else failwith d) [ "sql-params"; "sql-row"; "sql-conflict" ];
    Run.eq ~show (codes "(type t (record (x : int)) (derive sql-params sql-row))\n(type c (| A) (derive sql-conflict))\n") [];
    Run.eq ~show (dcodes (expand "(type t (record (x : int)) (derive sql-rwo))")) [ "expand/derive-unknown" ]);

  Run.register "sql-derive: key on a sql-conflict constructor parses" (fun () ->
    Run.eq ~show (codes "(type c (| (Orders-pkey (key \"orders_pkey\")) Orders-invoice-key) (derive sql-conflict))\n") [];
    Run.eq ~show (codes "(type c (| (Orders-pkey (key \"orders_pkey\")) Orders-invoice-key) (derive show))\n") [ "parse/bad-form" ])

(* the Sql_check twins on the Mssql constructors (the T-SQL lexer); the PG
   rules above run unchanged on the Sql ones *)

(* an Mssql query over [posts-in] (or unit) built by [ctor] with text [t] (nl source, quotes included) *)
let ms_q ?(params = "posts-in-to-sql") ?(ptypes = "[]") ctor t =
  let kind, conflicts = if ctor = "read-query" || ctor = "read-batch-query" || ctor = "read-flat-query" then ("Sql.read", "") else ("(Sql.write Sql.any-conflict)", " Sql.any-conflict-of-sql") in
  posts_in ^ Printf.sprintf "(val q : (Mssql.query %s unit %s) (Mssql.%s %s %s %s Sql.no-rows%s))\n" (p_of params) kind ctor t params ptypes conflicts

let ms_unit ctor t = ms_q ~params:"Sql.no-params" ctor (lit t)
let ms_blog = "select top (@limit) * from [posts] where id=@post and author=@author and owner=@session.role"

let init_mssql_check () =
  Run.register "sql-check: mssql clean" (fun () ->
    Run.eq ~show (codes (ms_q "read-query" (lit ms_blog))) [];
    Run.eq ~show (codes (ms_unit "write-query" "update posts set a = 1 output inserted.id")) [];
    Run.eq ~show (codes (ms_unit "batch-query" "declare @n int; set @n = @@rowcount; if @n > 0 begin select @n end")) [];
    Run.eq ~show (codes (ms_q ~ptypes:"[(tuple \"post\" (Sql.Int Sql.I8))]" "read-query" (lit ms_blog))) []);

  Run.register "sql-check: mssql mode-mismatch" (fun () ->
    let check ctor t msg =
      let src = ms_unit ctor t in
      Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes src) [ "sql/mode-mismatch" ];
      Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message msg
    in
    check "read-query" "update posts set a = 1" "`read-query` needs one select; this is a write: use `Mssql.write-query`";
    check "read-query" "declare @n int; select @n" "`read-query` needs one select; this is a batch: use `Mssql.batch-query`";
    check "read-query" "select 1 select 2" "`read-query` needs one select; this is a batch: use `Mssql.batch-query`";
    check "write-query" "select 1" "`write-query` needs one insert/update/delete/merge; this is a read: use `Mssql.read-query`";
    check "write-query" "update t set a = 1; select @@rowcount" "`write-query` needs one insert/update/delete/merge; this is a batch: use `Mssql.batch-query`");

  (* read-batch-query, a positive whitelist walk at depth 0 *)
  Run.register "sql-check: mssql read-batch-query accepts the batch forms" (fun () ->
    List.iter
      (fun t -> Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes (ms_unit "read-batch-query" t)) [])
      [ "select 1 as one";
        "declare @c int\nselect @c = id from t where a = 1\nselect name from t where id = @c";
        "declare @a int = 1, @b nvarchar(10) = N'x'; select @a as a, @b as b";
        "declare @n int; set @n = (select count(*) from t); select @n as n";
        "with c as (select id from t) select id from c";
        "declare @n int; if @n > 0 set @n = 1 else set @n = 2; select @n as n";
        "declare @n int; begin select @n = 1 end; select @n as n";
        "declare @n int; if exists (select 1 from t) begin set @n = 1 end; select @n as n";
        "select case when a = 1 then 'x' else 'y' end as k from t";
        "select a from t union all select a from u" ]);
  (* read-flat-query, the same walk with ~many:true: the retrieval selects of
     every set, under if/else too; at least one *)
  let flat_accepts =
    [ "select 1 as one";
      "declare @c int = 1; if @c is null select 'no such id' as error else select name from t where id = @c";
      "select a from t; select b from u";
      "declare @c int\nselect @c = id from t where a = 1\nif @c is null select 'none' as error else begin select name from t where id = @c; select 2 as n end";
      "declare @n int; set @n = (select count(*) from t); select @n as n";
      "with c as (select id from t) select id from c; select 1 as one" ]
  in
  Run.register "sql-check: mssql read-flat-query accepts if/else arms, sequential sets and one set" (fun () ->
    List.iter (fun t -> Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes (ms_unit "read-flat-query" t)) []) flat_accepts;
    (* read-batch-query still refuses the two-set and branch forms *)
    List.iter
      (fun t -> Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes (ms_unit "read-batch-query" t)) [ "sql/mode-mismatch" ])
      (List.filteri (fun i _ -> i = 1 || i = 2 || i = 3) flat_accepts));
  Run.register "sql-check: tsql_read_batch ~many agrees in both copies" (fun () ->
    let opt = function Some r -> r | None -> "accepted" in
    List.iter
      (fun t ->
        List.iter
          (fun many -> Run.eq ~show:opt (Nl.Sql_text.tsql_read_batch ~many t) (Nl_rt.Sql.tsql_read_batch ~many t))
          [ true; false ])
      (flat_accepts @ [ "declare @n int; select @n = 1"; "declare @n int; exec p; select 1 as a"; "" ]);
    Run.eq ~show:opt (Nl.Sql_text.tsql_read_batch ~many:true "declare @n int; exec p; select 1 as a")
      (Some "`read-flat-query` holds declare, set @local, select, with, if/else, begin/end: `exec` is refused");
    Run.eq ~show:opt (Nl.Sql_text.tsql_read_batch ~many:true "")
      (Some "`read-flat-query` needs at least one retrieval `select` (a select that sets no local)"));
  Run.register "sql-check: mssql read-flat-query keeps the shared refusals, DDL and the arity" (fun () ->
    Run.eq ~show (codes (ms_unit "read-flat-query" "select 1 as a into #t")) [ "sql/unsupported-feature" ];
    Run.eq ~show (codes (ms_unit "read-flat-query" "declare @n int; create table t (a int); select 1 as a")) [ "sql/unsupported-feature" ];
    Run.eq ~show (codes (ms_unit "read-flat-query" "begin tran; select 1 as a")) [ "sql/unsupported-feature" ];
    let src = "(val q : (Mssql.query unit unit Sql.read) (let ((q (Mssql.read-flat-query \"select 1\" Sql.no-params))) (q [] Sql.no-rows)))\n" in
    Run.eq ~show (codes src) [ "sql/non-literal" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "apply `Mssql.read-flat-query` to its text, params, types and rows in one call";
    let bare = "(val q : (Mssql.query unit unit Sql.read) (let ((f Mssql.read-flat-query)) (f \"select 1\" Sql.no-params [] Sql.no-rows)))\n" in
    Run.eq ~show (codes bare) [ "sql/non-literal" ]);
  (* read-flat-query keeps every refusal but the one-retrieval rules; the last three
     rows (no retrieval, two sets, a retrieval under if/else) are the read-batch-query-only ones *)
  Run.register "sql-check: mssql read-batch-query and read-flat-query refuse, naming the word" (fun () ->
    let check ?(ctor = "read-batch-query") t word =
      let src = ms_unit ctor t in
      Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes src) [ "sql/mode-mismatch" ];
      Run.contains (List.hd (Testlib.diags src)).message (Printf.sprintf "`%s`" word)
    in
    let rows =
      [ ("declare @n int; insert into t (a) values (1); select 1 as a", "insert");
        ("declare @n int; update t set a = 1; select 1 as a", "update");
        ("declare @n int; delete from t; select 1 as a", "delete");
        ("declare @n int; merge t using u on 1 = 1 when matched then delete; select 1 as a", "merge");
        ("declare @n int; exec p; select 1 as a", "exec");
        ("declare @n int; execute sp_executesql N'select 1'; select 1 as a", "execute");
        ("p_proc; select 1 as a", "p_proc");
        ("declare @n int; waitfor delay '00:00:01'; select 1 as a", "waitfor");
        ("declare @n int; while @n < 2 set @n = @n + 1; select 1 as a", "while");
        ("declare @n int; goto x; select 1 as a", "goto");
        ("declare @n int; raiserror('x', 1, 1); select 1 as a", "raiserror");
        ("declare @n int; print 'x'; select 1 as a", "print");
        ("declare @n int; return; select 1 as a", "return");
        ("declare @n int; open c; select 1 as a", "open");
        ("declare @n int; fetch next from c; select 1 as a", "fetch");
        ("declare @n int; close c; select 1 as a", "close");
        ("declare @n int; deallocate c; select 1 as a", "deallocate");
        ("declare @n int; kill 52; select 1 as a", "kill");
        ("declare @n int; dbcc checkdb; select 1 as a", "dbcc");
        ("declare @n int; backup database d to disk = 'x'; select 1 as a", "backup");
        ("declare @n int; restore database d from disk = 'x'; select 1 as a", "restore");
        ("declare @n int; bulk insert t from 'x'; select 1 as a", "bulk");
        ("declare @n int; use d; select 1 as a", "use");
        ("declare @n int; checkpoint; select 1 as a", "checkpoint");
        ("declare @n int; reconfigure; select 1 as a", "reconfigure");
        ("declare @n int; shutdown; select 1 as a", "shutdown");
        ("declare @n int; send on conversation @n; select 1 as a", "send");
        ("declare @n int; receive top (1) * from q; select 1 as a", "receive");
        ("declare @n int; get conversation group @n from q; select 1 as a", "get");
        ("declare @n int; throw 50000, 'x', 1; select 1 as a", "throw");
        ("declare @t table (a int); select 1 as a", "table");
        ("declare c cursor for select 1; select 1 as a", "cursor");
        ("declare @c cursor; select 1 as a", "cursor");
        ("declare @n int; set rowcount 1; select 1 as a", "rowcount");
        ("declare @n int; set lock_timeout 1; select 1 as a", "lock_timeout");
        ("declare @n int; set transaction isolation level serializable; select 1 as a", "transaction");
        ("declare @n int; set xact_abort on; select 1 as a", "xact_abort");
        ("declare @n int; begin try select 1 as a end try begin catch select 2 as a end catch", "try");
        ("declare @n int; select 1 as a output", "output");
        ("declare @n int; select @n = 1", "select");
        ("select 1 as a; select 2 as a", "select");
        ("declare @n int; if @n > 0 select 1 as a else select 2 as a", "if") ]
    in
    List.iter (fun (t, w) -> check t w) rows;
    List.iteri (fun i (t, w) -> if i < List.length rows - 3 then check ~ctor:"read-flat-query" t w) rows;
    check ~ctor:"read-flat-query" "declare @n int; select @n = 1" "read-flat-query";
    Run.contains (List.hd (Testlib.diags (ms_unit "read-flat-query" "declare @n int; select @n = 1"))).message "at least one retrieval");
  (* a write or a refused statement inside an if/else arm is refused by
     read-flat-query as at depth 0, naming the word, in the checker and in both walk copies *)
  Run.register "sql-check: mssql read-flat-query refuses a write in an if/else arm" (fun () ->
    let rows =
      [ ("declare @c int; if @c is null select 1 as e else insert t values (1)", "insert");
        ("declare @c int; if @c = 1 begin select 1 as a; update t set a = 1 end", "update");
        ("declare @c int; if @c = 1 select 1 as a else exec p", "exec");
        ("declare @c int; if @c = 1 select 1 as a else waitfor delay '0:0:1'", "waitfor") ]
    in
    List.iter
      (fun (t, w) ->
        let src = ms_unit "read-flat-query" t in
        Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes src) [ "sql/mode-mismatch" ];
        Run.contains (List.hd (Testlib.diags src)).message (Printf.sprintf "`%s`" w);
        let opt = function Some r -> r | None -> "accepted" in
        Run.eq ~show:opt (Nl.Sql_text.tsql_read_batch ~many:true t) (Nl_rt.Sql.tsql_read_batch ~many:true t);
        Run.eq ~show:string_of_bool (Nl.Sql_text.tsql_read_batch ~many:true t <> None) true)
      rows);
  (* the walk refuses a depth-0 select … into on its own, whatever tsql_kind says first *)
  Run.register "sql-check: tsql_read_batch refuses select … into by itself, in both copies" (fun () ->
    List.iter
      (fun t ->
        List.iter
          (fun r -> match r with Some m -> Run.contains m "`into`" | None -> failwith (t ^ ": accepted"))
          [ Nl.Sql_text.tsql_read_batch ~many:false t; Nl_rt.Sql.tsql_read_batch ~many:false t ])
      [ "declare @n int; select a into t2 from t"; "select a into #t from t"; "select 1 as a into dbo.t2" ];
    Run.eq (Nl.Sql_text.tsql_read_batch ~many:false "select (select 1 into x) as a") None);
  (* a depth-0 statement keyword inside a select/set/if/declare segment starts a
     second statement; read-batch-query refuses it by name and read-query calls the text a batch *)
  Run.register "sql-check: an unseparated second statement is refused by read-batch-query and read-query" (fun () ->
    let smuggles =
      [ ("declare @n int; select @n = 1 disable trigger tr on t; select 1 as a", "disable"); ("select 1 as a writetext t.c 0x00 'x'", "writetext");
        ("select 1 as a updatetext t.c 0x00 0 0 'x'", "updatetext"); ("select 1 as a enable trigger tr on t", "enable");
        ("select 1 as a add signature to p by certificate c", "add"); ("select 1 as a setuser 'u'", "setuser");
        ("select 1 as a revert", "revert"); ("select 1 as a readtext t.c 0x00 0 0", "readtext");
        ("select 1 as a dump database d to x", "dump"); ("select 1 as a load database d from x", "load");
        ("select 1 as a receive top (1) * from q", "receive"); ("select 1 as a send on conversation 0x00 (0x00)", "send");
        ("select 1 as a move conversation 0x00 to 0x00", "move"); ("select 1 as a get conversation group 0x00 from q", "get");
        ("select a from t rows fetch next from c", "fetch");
        ("declare @n int; set @n = 1 disable trigger tr on t; select @n as a", "disable");
        ("declare @n int = 1 setuser; select @n as a", "setuser");
        ("declare @n int; if @n > 0 enable trigger tr on t; select @n as a", "enable") ]
    in
    List.iter
      (fun (t, w) ->
        let src = ms_unit "read-batch-query" t in
        Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes src) [ "sql/mode-mismatch" ];
        Run.contains (List.hd (Testlib.diags src)).message (Printf.sprintf "`%s`" w);
        Run.eq ~show:(fun l -> "read-query " ^ t ^ ": " ^ show l) (codes (ms_unit "read-query" t)) [ "sql/mode-mismatch" ])
      smuggles;
    List.iter
      (fun t ->
        Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes (ms_unit "read-query" t)) [];
        Run.eq ~show:(fun l -> t ^ ": " ^ show l) (codes (ms_unit "read-batch-query" t)) [])
      [ "select a from t order by a offset 0 rows fetch next 1 rows only"; "select a from t with (nolock)";
        "select top 5 with ties a from t order by a"; "select [open], [close] from t"; "select enable, disable from t where enable = 1";
        "select move, get from t"; "select a from t order by a offset 0 rows fetch next 5 rows only" ];
    let t = "select a rows fetch next from c into @x" in
    Run.eq (Nl.Sql_text.tsql_kind t = `Read || Nl_rt.Sql.tsql_kind t = `Read) false;
    Run.eq (Nl.Sql_text.tsql_read_batch ~many:false t = None || Nl_rt.Sql.tsql_read_batch ~many:false t = None) false);
  Run.register "sql-check: mssql read-batch-query keeps the shared refusals and DDL" (fun () ->
    Run.eq ~show (codes (ms_unit "read-batch-query" "select 1 as a into #t")) [ "sql/unsupported-feature" ];
    Run.eq ~show (codes (ms_unit "read-batch-query" "declare @n int; select a into t2 from t")) [ "sql/unsupported-feature" ];
    Run.eq ~show (codes (ms_unit "read-batch-query" "declare @n int; create table t (a int); select 1 as a")) [ "sql/unsupported-feature" ];
    Run.eq ~show (codes (ms_unit "read-batch-query" "begin tran; select 1 as a")) [ "sql/unsupported-feature" ]);

  Run.register "sql-check: mssql bad-placeholder" (fun () ->
    let src = ms_unit "read-query" "select * from t where a = @p1" in
    Run.eq ~show (codes src) [ "sql/bad-placeholder"; "sql/param-missing" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "`@p1` is reserved for the positional rewrite (@p1, @p2, ...): rename it";
    Run.eq ~show (codes (ms_unit "batch-query" "declare @P2 int; set @P2 = 1")) [ "sql/bad-placeholder" ];
    (* the glued-operator rule is PG-only: =@x is = then a placeholder *)
    Run.eq ~show (codes (ms_q "read-query" (lit "select * from t where id=@post and a=@author and b=@session.role and c<@limit"))) []);

  Run.register "sql-check: mssql params (locals excluded)" (fun () ->
    Run.eq ~show (codes (ms_unit "batch-query" "declare @n int, @m int; set @n = 1; select @n, @m, @@rowcount")) [];
    let src = ms_unit "read-query" "select @x" in
    Run.eq ~show (codes src) [ "sql/param-missing" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "`@x` is not a field of `unit`";
    let src = ms_q "batch-query" (lit "declare @post int; set @post = @author; select @limit, @session.role") in
    Run.eq ~show (codes src) [ "sql/param-unreferenced" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "field `post` of `posts-in` is not a `@post` in the query");

  Run.register "sql-check: mssql unsupported-feature" (fun () ->
    List.iter
      (fun ctor ->
        List.iter
          (fun t -> Run.eq ~show:(fun l -> ctor ^ " " ^ t ^ ": " ^ show l) (codes (ms_unit ctor t)) [ "sql/unsupported-feature" ])
          [ "create table t (a int)"; "drop table t"; "alter table t add b int"; "truncate table t"; "select a into t2 from t";
            "select * from #t"; "update ##g set a = 1"; "select 1\nGO\n"; "select 1\nGO -- c\n"; "grant select on t to u"; "set nocount on; update t set a = 1"; "set implicit_transactions on"; "begin tran; update t set a = 1; commit";
            "rollback" ])
      [ "read-query"; "write-query"; "batch-query" ];
    let msg t = (List.hd (Testlib.diags (ms_unit "batch-query" t))).message in
    Run.eq ~show:Fun.id (msg "create table t (a int)")
      "DDL (create, alter, drop, truncate, grant, revoke, deny, select ... into) is refused in a query: migrations are `nl-sql migrate` (11 §6)";
    Run.contains (msg "begin transaction") "use `Mssql.transaction`";
    Run.contains (msg "select 1\ngo") "`GO`";
    Run.contains (msg "set nocount on") "`set nocount`";
    Run.contains (msg "set implicit_transactions on; update t set a = 1") "`set implicit_transactions`";
    Run.contains (msg "select * from #t") "`#temp`");

  Run.register "sql-check: mssql unsupported-type" (fun () ->
    let src = ms_q ~ptypes:"[(tuple \"post\" (Sql.Int Sql.I8)) (tuple \"author\" (Sql.Unsupported \"money\"))]" "read-query" (lit ms_blog) in
    Run.eq ~show (codes src) [ "sql/unsupported-type" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message
      "`money` has no SQL Server parameter type (`Sql.Unsupported`): change the field's type or give its sqltype by hand";
    (* through a same-file val *)
    let ts = "(val ts : (list (tuple string Mssql.sqltype)) [(tuple \"author\" (Sql.Unsupported \"geo\"))])\n" in
    Run.eq ~show (codes (ts ^ ms_q ~ptypes:"ts" "read-query" (lit ms_blog))) [ "sql/unsupported-type" ];
    (* PG never reads ptypes: Sql.read-query takes none *)
    Run.eq ~show (codes (ts ^ read_q (lit blog))) []);

  Run.register "sql-check: mssql non-literal and partial" (fun () ->
    let src = "(fn mk ((t : string)) : (Mssql.query unit unit Sql.read) (Mssql.read-query t Sql.no-params [] Sql.no-rows))\n" in
    Run.eq ~show (codes src) [ "sql/non-literal" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message
      "the query text must be a string literal: `Mssql.read-query`/`read-batch-query`/`read-flat-query`/`write-query`/`batch-query` read it at compile time";
    let src = "(val q : (Mssql.query unit unit Sql.read) (let ((q (Mssql.read-query \"select 1\" Sql.no-params))) (q [] Sql.no-rows)))\n" in
    Run.eq ~show (codes src) [ "sql/non-literal" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "apply `Mssql.read-query` to its text, params, types and rows in one call";
    let bare = "(val q : (Mssql.query unit unit Sql.read) (let ((f Mssql.read-query)) (f \"select 1\" Sql.no-params [] Sql.no-rows)))\n" in
    Run.eq ~show (codes bare) [ "sql/non-literal" ];
    (* the read batch takes read-query's arity *)
    let src = "(val q : (Mssql.query unit unit Sql.read) (let ((q (Mssql.read-batch-query \"select 1\" Sql.no-params))) (q [] Sql.no-rows)))\n" in
    Run.eq ~show (codes src) [ "sql/non-literal" ];
    Run.eq ~show:Fun.id (List.hd (Testlib.diags src)).message "apply `Mssql.read-batch-query` to its text, params, types and rows in one call");

  Run.register "sql-check: mssql message length" (fun () ->
    let long = String.make 200 'p' in
    let srcs =
      [ ms_unit "read-query" "update t set a = 1"; ms_unit "write-query" "declare @n int"; ms_unit "batch-query" "select * from #t";
        ms_unit "batch-query" "begin tran"; ms_unit "batch-query" "select 1\nGO"; ms_unit "batch-query" "set nocount on";
        ms_unit "batch-query" "create table t (a int)"; ms_unit "read-query" ("select @p1" ^ " and @" ^ long);
        ms_q ~ptypes:(Printf.sprintf "[(tuple \"a\" (Sql.Unsupported %S))]" long) "read-query" (lit ms_blog);
        ms_unit "read-batch-query" ("declare @n int; " ^ long ^ "; select 1 as a"); ms_unit "read-batch-query" "declare @n int; select @n = 1";
        ms_unit "read-batch-query" "if 1 = 1 select 1 as a" ]
    in
    List.iter
      (fun src ->
        List.iter
          (fun (d : Nl.Diag.t) ->
            if String.length d.message > 160 then failwith (Printf.sprintf "%s: %d bytes: %s" d.code (String.length d.message) d.message);
            if String.ends_with ~suffix:"." d.message then failwith ("trailing period: " ^ d.message))
          (Testlib.diags src))
      srcs);

  Run.register "sql-check: mssql gate" (fun () ->
    Run.eq (Nl.Sql_check.mentions (Testlib.tast_file ~name:"t" (ms_unit "read-query" "select 1"))) true);

  (* the T-SQL twin of sql/no-count, keyed on Nl_rt_mssql.exec_count *)
  Run.register "sql-check: mssql no-count" (fun () ->
    let wq ?(ctor = "write-query") t = Printf.sprintf "(Mssql.%s %s Sql.no-params [] Sql.no-rows Sql.any-conflict-of-sql)" ctor (lit t) in
    let qty = "(Mssql.query unit unit (Sql.write Sql.any-conflict))" in
    let go q = "(fn go ((c : (Mssql.conn Sql.rw))) : unit (borrow c) (match (Mssql.exec-count c " ^ q ^ " ()) (_ ())))\n" in
    let top t = "(val q : " ^ qty ^ " " ^ wq t ^ ")\n" ^ go "q" in
    Run.eq ~show (codes (go (wq "update t set a = 1 output inserted.id"))) [ "sql/no-count" ];
    Run.eq ~show (codes (top "insert into t (a) output inserted.a values (1)")) [ "sql/no-count" ];
    Run.eq ~show (codes (go (wq ~ctor:"batch-query" "declare @n int; update t set a = 1"))) [ "sql/no-count" ];
    Run.eq ~show (codes (go (wq "update t set a = 1 where id = 2"))) [];
    Run.eq ~show (codes (top "delete from t where id = 1")) [];
    Run.eq ~show (codes ("(fn go ((c : (Mssql.conn Sql.rw)) (q : " ^ qty ^ ")) : unit (borrow c) (match (Mssql.exec-count c q ()) (_ ())))\n")) [];
    let d = List.hd (Testlib.diags (go (wq "update t set a = 1 output inserted.id"))) in
    Run.eq ~show:Fun.id d.message "`exec-count` needs one insert/update/delete/merge with no output clause; a batch or an output has no row count");

  (* the ro kind is the whole read-only guard, so exec on a read-only connection is a type error *)
  Run.register "sql-check: mssql exec needs rw" (fun () ->
    let src rw verb =
      Printf.sprintf
        "(fn go ((c : (Mssql.conn %s)) (q : (Mssql.query unit unit (Sql.write Sql.any-conflict)))) : unit (borrow c)\n  (match (%s c q ()) (_ ())))\n"
        rw verb
    in
    List.iter
      (fun verb ->
        Run.eq ~show (codes (src "Sql.ro" verb)) [ "type/mismatch" ];
        Run.eq ~show (codes (src "Sql.rw" verb)) [])
      [ "Mssql.exec"; "Mssql.exec-count" ];
    let tx rw = Printf.sprintf "(fn go ((c : (Mssql.conn %s))) : unit (borrow c) (match (Mssql.transaction c (lambda ((t : (Mssql.conn Sql.rw))) (Ok 1))) (_ ())))\n" rw in
    Run.eq ~show (codes (tx "Sql.ro")) [ "type/mismatch" ];
    hinted (src "Sql.ro" "Mssql.exec") "writes need a read-write connection: `Mssql.connect` or `Mssql.pool`");

  Run.register "nli: mssql running vals" (fun () ->
    let src = match List.assoc_opt "Mssql" Nl.Nli.prelude_files with Some s -> s | None -> failwith "no prelude Mssql" in
    List.iter
      (fun l -> if not (has src l) then failwith ("missing: " ^ l))
      [ "(val make-config : (-> (~host : string) (~port : int) (~user : string) (~password : Secret.t) (~database : string) (~tls : tls) (~trust : trust) config) (shim \"Nl_rt_mssql.make_config\") (pure))";
        "(val connect : (-> Eio.sw Eio.net Eio.clock config (result (conn Sql.rw) Sql.error)) (shim \"Nl_rt_mssql.connect\"))";
        "(val connect-read-only : (-> Eio.sw Eio.net Eio.clock config (result (conn Sql.ro) Sql.error)) (shim \"Nl_rt_mssql.connect_read_only\"))";
        "(val fetch : (-> (c : (conn k)) (query p r Sql.read) p (result (list r) Sql.error)) (shim \"Nl_rt_mssql.fetch\") (borrow c))";
        "(val exec : (-> (c : (conn Sql.rw)) (query p r (Sql.write c2)) p (Outcome.t (list r) (Sql.write-error c2))) (shim \"Nl_rt_mssql.exec\") (borrow c))";
        "(val exec-count : (-> (c : (conn Sql.rw)) (query p unit (Sql.write c2)) p (Outcome.t int (Sql.write-error c2))) (shim \"Nl_rt_mssql.exec_count\") (borrow c))";
        "(val transaction : (-> (c : (conn Sql.rw)) (-> (conn Sql.rw) (result a e)) (Outcome.t a (Sql.tx-error e))) (shim \"Nl_rt_mssql.transaction\") (borrow c))";
        "(val with-conn : (-> (pool k) (-> (conn k) (result a e)) (result a (Sql.pooled e))) (shim \"Nl_rt_mssql.with_conn\"))" ];
    (* every running val's shim is Nl_rt_mssql.<name>, and each prints back through the vocabulary *)
    let page = Yojson.Safe.to_string (Nl.Tools.bindings_json ()) in
    List.iter
      (fun n -> if not (has page ("Mssql." ^ n)) then failwith ("vocab lacks Mssql." ^ n))
      [ "make-config"; "connect"; "connect-read-only"; "close"; "fetch"; "fetch-first?"; "exec"; "exec-count"; "transaction"; "pool"; "pool-read-only"; "with-conn"; "close-pool" ]);

  Run.register "nli: mssql query constructors" (fun () ->
    let src = match List.assoc_opt "Mssql" Nl.Nli.prelude_files with Some s -> s | None -> failwith "no prelude Mssql" in
    List.iter
      (fun l -> if not (has src l) then failwith ("missing: " ^ l))
      [ "(val read-query : (-> string (-> p (list (tuple string Sql.value))) (list (tuple string sqltype)) (-> Sql.row (result r Sql.decode-error)) (query p r Sql.read)) (shim \"Nl_rt.Sql.mssql_read_query\") (pure))";
        "(val write-query : (-> string (-> p (list (tuple string Sql.value))) (list (tuple string sqltype)) (-> Sql.row (result r Sql.decode-error)) (-> string (option c)) (query p r (Sql.write c))) (shim \"Nl_rt.Sql.mssql_write_query\") (pure))";
        "(val batch-query : (-> string (-> p (list (tuple string Sql.value))) (list (tuple string sqltype)) (-> Sql.row (result r Sql.decode-error)) (-> string (option c)) (query p r (Sql.write c))) (shim \"Nl_rt.Sql.mssql_batch_query\") (pure))";
        "(val text-of : (-> (query p r m) string) (shim \"Nl_rt.Sql.text_of\") (pure))";
        "(val param-names : (-> (query p r m) (list string)) (shim \"Nl_rt.Sql.param_names\") (pure))" ])

(* the raw drivers and raw-text executors are not shimmable; Sqlite3 and the
   typed runtime heads stay admitted *)
let raw_nli_diags nli =
  let d = Testlib.temp_dir "nl-sp" "" in
  let files = [ ("x.nli", nli); ("t.nl", "(import X (ocaml \"x.nli\"))\n") ] in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  List.filter Nl.Diag.is_error (snd (Testlib.run ~send:true ~file:(Filename.concat d "t.nl") (List.assoc "t.nl" files)))

let raw_nli_codes nli = List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) (raw_nli_diags nli)

(* the .nli imported under [imodule] (an unshimmed val's OCaml path is [imodule].<name>) *)
let raw_import_codes ~imodule nli =
  let d = Testlib.temp_dir "nl-sp" "" in
  let files = [ ("x.nli", nli); ("t.nl", Printf.sprintf "(import %s (ocaml \"x.nli\"))\n" imodule) ] in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  List.filter_map
    (fun (d : Nl.Diag.t) -> if Nl.Diag.is_error d then Some (d.code ^ " " ^ d.message) else None)
    (snd (Testlib.run ~send:true ~file:(Filename.concat d "t.nl") (List.assoc "t.nl" files)))

(* the reason verbatim; short enough that the whole message survives the 160-byte cut (10 §1), so no
   normalise_message here: the pin is the full text *)
let sql_reason = "raw driver: query texts are checked from literals (Sql.read-query/write-query, Mssql twins)"
let m_sql_message what = what ^ " is not importable; " ^ sql_reason
let m_sql what = "send/forbidden-import " ^ m_sql_message what

let init_raw_drivers () =
  Run.register "sql-check: a user .nli may not shim a raw SQL driver or a raw-text executor" (fun () ->
    let show = String.concat " | " in
    let shims =
      [ "Nl_rt_sql_io.M.connect"; "Nl_rt_sql_io.M.simple_query"; "Pgx.connect"; "Pgx_unix.connect"; "Pgx_async.connect";
        "Pgx_lwt.connect"; "Pgx_lwt_unix.connect"; "Postgresql.connection"; "Mysql.connect"; "Caqti_eio.connect";
        "Caqti_eio_unix.connect"; "Caqti_blocking.connect"; "Caqti_lwt.connect"; "Caqti_lwt_unix.connect";
        "Caqti_async.connect"; "Caqti_request.create"; "Caqti_type.string"; "Nl_rt_sql.exec_batch";
        "Nl_rt_mssql.exec_batch"; "Nl_rt_mssql.describe_rows" ]
    in
    List.iter (fun shim -> Run.eq ~show (raw_nli_codes (Printf.sprintf "(val f : (-> int int) (shim %S))\n" shim)) [ m_sql shim ]) shims;
    (* every refused path's message reaches the user whole, the 160-byte cut leaves it as it is (no …);
       Nl_rt_mssql.describe_rows is named, and the longest path in the list is checked too *)
    let whole what = let m = m_sql_message what in Run.eq ~show:Fun.id (Nl.Diag.normalise_message m) m in
    whole "Nl_rt_mssql.describe_rows";
    whole (List.fold_left (fun a s -> if String.length s > String.length a then s else a) "" shims);
    (* a type shim too *)
    Run.eq ~show (raw_nli_codes "(type a opaque (shim \"Pgx_unix.t\"))\n") [ m_sql "Pgx_unix.t" ];
    let title = match raw_nli_diags "(val f : (-> int int) (shim \"Pgx.execute\"))\n" with
      | [ d ] -> String.concat "|" (List.map (fun (x : Nl.Diag.fix) -> x.title) d.fixes)
      | ds -> failwith (show (List.map Nl.Diag.code ds))
    in
    Run.eq ~show:Fun.id title "use Sql.read-query or Sql.write-query on a literal text (or Mssql.read-query, write-query)");
  Run.register "sql-check: Sqlite3 and the typed runtime heads stay shimmable" (fun () ->
    List.iter
      (fun shim -> Run.eq ~show:(String.concat " | ") (raw_nli_codes (Printf.sprintf "(val f : (-> int int) (shim %S))\n" shim)) [])
      [ "Sqlite3.exec"; "Nl_rt_sql.config_of_with"; "Nl_rt_sql.pool_lazy"; "Nl_rt_mssql.config_of_with"; "Nl_rt_mssql.connect";
        "Nl_rt_tds.connect"; "Mypgx.connect"; "Mylib.Pgx.connect" ]);
  (* an UNSHIMMED val's OCaml name is the emitter's spelling (Emit.var_text -> Mlname.user_value:
     `-` to `_`, first letter lower-cased), so `(val exec-batch ..)` under `(import Nl_rt_sql ..)` emits
     `Nl_rt_sql.exec_batch` (pinned below with send off) and is refused as that path, not as the nl spelling *)
  Run.register "sql-check: an unshimmed hyphenated val is checked in its OCaml spelling" (fun () ->
    let show = String.concat " | " in
    let d = Testlib.temp_dir "nl-sp" "" in
    Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc "(val exec-batch : (-> int int))\n");
    let f = match Testlib.run ~send:false ~file:(Filename.concat d "t.nl") "(import Nl_rt_sql (ocaml \"x.nli\"))\n(fn g ((n : int)) : int (Nl_rt_sql.exec-batch n))\n" with
      | Some f, _ -> f | None, ds -> failwith (show (List.map Nl.Diag.code ds)) in
    let o = match Nl.Emit_file.file f with Ok o -> o | Error ds -> failwith (Nl.Diag.code (List.hd ds)) in
    Run.contains o.ml "Nl_rt_sql.exec_batch";
    List.iter
      (fun (imodule, name) ->
        Run.eq ~show
          (raw_import_codes ~imodule (Printf.sprintf "(val %s : (-> int int))\n" name))
          [ m_sql (imodule ^ "." ^ name) ])
      [ ("Nl_rt_sql", "exec-batch"); ("Nl_rt_mssql", "exec-batch"); ("Nl_rt_mssql", "describe-rows");
        ("Nl_rt_sql", "Exec-batch") ];
    (* a hyphenated val under an admitted head is still fine *)
    Run.eq ~show (raw_import_codes ~imodule:"Nl_rt_sql" "(val config-of-with : (-> int int))\n") []);
  (* protected_systhread runs a closure on a systhread: the Par reason *)
  Run.register "sql-check: Nl_rt_sql.protected_systhread is refused with the Par reason" (fun () ->
    Run.eq ~show:(String.concat " | ")
      (raw_nli_codes "(val f : (-> int int) (shim \"Nl_rt_sql.protected_systhread\"))\n")
      [ "send/forbidden-import Nl_rt_sql.protected_systhread is not importable; use Par (07 §6)" ]);
  (* a dotless val shim is emitted qualified by the import's path
     (Emit.var_text: `| _ -> qualify ec path (uv ec ml)`, so `(shim "exec_batch")` under `(import Nl_rt_sql ..)`
     prints `Nl_rt_sql.exec_batch`), and bare after `open Nl_rt_sql` under `(open Nl_rt_sql)` (Emit TOpen prints
     `open Nl_rt_sql`); so it is checked as `<import>.<shim>`, heads and paths alike. `nl emit` prints the
     admitted twin under `Mylib` as `let g (n : int) : int = Mylib.exec_batch n` and `open Mylib` .. `= exec_batch n` *)
  Run.register "sql-check: a dotless val shim is checked under its import's path" (fun () ->
    let show = String.concat " | " in
    let raw = "(val raw : (-> int int) (shim \"exec_batch\"))\n" in
    let emitted prog =
      let d = Testlib.temp_dir "nl-sp" "" in
      Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc raw);
      let f = match Testlib.run ~send:false ~file:(Filename.concat d "t.nl") prog with
        | Some f, _ -> f | None, ds -> failwith (show (List.map Nl.Diag.code ds)) in
      match Nl.Emit_file.file f with Ok o -> o.ml | Error ds -> failwith (Nl.Diag.code (List.hd ds))
    in
    let imp = "(import Nl_rt_sql (ocaml \"x.nli\"))\n" in
    Run.contains (emitted (imp ^ "(fn g ((n : int)) : int (Nl_rt_sql.raw n))\n")) "Nl_rt_sql.exec_batch";
    let opened = emitted (imp ^ "(open Nl_rt_sql)\n(fn g ((n : int)) : int (raw n))\n") in
    Run.contains opened "open Nl_rt_sql";
    Run.contains opened "= exec_batch n";
    Run.eq ~show (raw_import_codes ~imodule:"Nl_rt_sql" raw) [ m_sql "Nl_rt_sql.exec_batch" ];
    (* the (open M) program is refused the same: the check reads the import, not the use *)
    let d = Testlib.temp_dir "nl-sp" "" in
    Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc raw);
    Run.eq ~show
      (List.filter_map
         (fun (d : Nl.Diag.t) -> if Nl.Diag.is_error d then Some (d.code ^ " " ^ d.message) else None)
         (snd (Testlib.run ~send:true ~file:(Filename.concat d "t.nl") (imp ^ "(open Nl_rt_sql)\n(fn g ((n : int)) : int (raw n))\n"))))
      [ m_sql "Nl_rt_sql.exec_batch" ];
    Run.eq ~show (raw_import_codes ~imodule:"Nl_rt_mssql" "(val raw : (-> int int) (shim \"describe_rows\"))\n")
      [ m_sql "Nl_rt_mssql.describe_rows" ];
    Run.eq ~show (raw_import_codes ~imodule:"Pgx_unix" "(val c : (-> int int) (shim \"connect\"))\n") [ m_sql "Pgx_unix.connect" ];
    Run.eq ~show (raw_import_codes ~imodule:"Nl_rt_sql" "(val p : (-> int int) (shim \"protected_systhread\"))\n")
      [ "send/forbidden-import Nl_rt_sql.protected_systhread is not importable; use Par (07 §6)" ];
    (* an admitted dotless shim under an admitted head is still fine, and importing Nl_rt_sql is not refused *)
    Run.eq ~show (raw_import_codes ~imodule:"Nl_rt_sql" "(val c : (-> int int) (shim \"config_of_with\"))\n") []);
  (* a compound type shim takes the reason of its first forbidden inner path *)
  Run.register "sql-check: a compound type shim gets the sql reason" (fun () ->
    let show = String.concat " | " in
    Run.eq ~show (raw_nli_codes "(type t opaque (shim \"(int, Pgx.t) result\"))\n") [ m_sql "(int, Pgx.t) result" ];
    Run.eq ~show (raw_nli_codes "(type a opaque (shim \"string Pgx_unix.t\"))\n") [ m_sql "string Pgx_unix.t" ];
    (* the more specific hints win over the sql reason *)
    Run.eq ~show (raw_nli_codes "(type a opaque (shim \"int Atomic.t\"))\n")
      [ "send/forbidden-import int Atomic.t is not importable; use the prelude Atomic (07 §4.1)" ];
    Run.eq ~show (raw_nli_codes "(type p opaque (shim \"Eio.Resource.t Nl_rt_eio.path\"))\n")
      [ "send/forbidden-import Eio.Resource.t Nl_rt_eio.path is not importable; the runtime is reached only through the prelude modules that wrap it (11 §6)" ]);
  (* a module-relative shim path is emitted as written. Emit TOpen prints `open P`
     (emit.ml: `| TOpen (path, _) -> Some ("open " ^ concat "." (List.map (mod_seg ec) path))`) and Emit.var_text
     prints a dotted val shim as written (`| [] when String.contains ml '.'` .. `qualify ec (List.rev rev_mods)
     (uv ec name)`), so after `open Nl_rt_sql_io` the text `M.connect` is OCaml's `Nl_rt_sql_io.M.connect` (Pgx.S in
     full). Emit_file prints the admitted twin under `Mylib` below as `open Mylib` .. `M.connect n`. The
     check reads the shim as written AND under the import and every open; either forbidden refuses *)
  Run.register "sql-check: a relative shim under (open M) is checked in both readings" (fun () ->
    let show = String.concat " | " in
    let run ?(extra = []) nli prog =
      let d = Testlib.temp_dir "nl-sp" "" in
      List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) (("x.nli", nli) :: extra);
      Testlib.run ~send:true ~file:(Filename.concat d "t.nl") prog
    in
    let codes ?extra nli prog =
      List.filter_map (fun (d : Nl.Diag.t) -> if Nl.Diag.is_error d then Some (d.code ^ " " ^ d.message) else None) (snd (run ?extra nli prog))
    in
    let io = "(import Nl_rt_sql_io (ocaml \"x.nli\"))\n" in
    let opened = io ^ "(open Nl_rt_sql_io)\n" in
    let conn = "(val conn : (-> int int) (shim \"M.connect\"))\n" in
    Run.eq ~show (codes conn opened) [ m_sql "Nl_rt_sql_io.M.connect" ];
    Run.eq ~show (codes "(type c opaque (shim \"M.t\"))\n" opened) [ m_sql "Nl_rt_sql_io.M.t" ];
    (* qualified use, no open: refused conservatively (emitted as written, [M.execute] names a top-level [M];
       an import named by a forbidden head is read as if opened) *)
    Run.eq ~show (codes "(val run : (-> int int) (shim \"M.execute\"))\n" (io ^ "(fn g ((n : int)) : int (Nl_rt_sql_io.run n))\n"))
      [ m_sql "Nl_rt_sql_io.M.execute" ];
    (* an open of a second import reaches the first import's relative shim too *)
    Run.eq ~show
      (codes ~extra:[ ("y.nli", "(val k : (-> int int) (shim \"Stdlib.succ\"))\n") ] conn
         "(import Foo (ocaml \"x.nli\"))\n(import Nl_rt_sql_io (ocaml \"y.nli\"))\n(open Nl_rt_sql_io)\n")
      [ m_sql "Nl_rt_sql_io.M.connect" ];
    (* the runtime under (open Nl_rt): the runtime reason *)
    Run.eq ~show
      (codes "(val s : (-> int int) (shim \"Deploy.select_with\"))\n" "(import Nl_rt (ocaml \"x.nli\"))\n(open Nl_rt)\n")
      [ "send/forbidden-import Nl_rt.Deploy.select_with is not importable; the runtime is reached only through the prelude modules that wrap it (11 §6)" ];
    (* admitted: a dotless admitted shim under (open Nl_rt_sql), a nested admitted path under (open Mylib), and
       anchored shims under an import of a forbidden head (no import is refused by name, but under such an import every
       non-anchored dotted shim is refused too) *)
    Run.eq ~show (codes "(val c : (-> int int) (shim \"config_of_with\"))\n" "(import Nl_rt_sql (ocaml \"x.nli\"))\n(open Nl_rt_sql)\n") [];
    let mylib = "(import Mylib (ocaml \"x.nli\"))\n(open Mylib)\n" in
    Run.eq ~show (codes "(val f : (-> int int) (shim \"Sub.f\"))\n" mylib) [];
    Run.eq ~show (codes "(val f : (-> int int) (shim \"Mylib.Sub.f\"))\n" mylib) [];
    Run.eq ~show
      (codes "(val c : (-> int int) (shim \"Nl_rt_sql.config_of_with\"))\n(val k : (-> int int) (shim \"Stdlib.succ\"))\n" opened)
      [];
    (* the emitted text, on the admitted twin *)
    let ml =
      match run conn (mylib ^ "(fn g ((n : int)) : int (conn n))\n") with
      | Some f, _ -> (match Nl.Emit_file.file f with Ok o -> o.ml | Error ds -> failwith (Nl.Diag.code (List.hd ds)))
      | None, ds -> failwith (show (List.map Nl.Diag.code ds))
    in
    Run.contains ml "open Mylib";
    Run.contains ml "M.connect n");
  (* a dotted item with a dotless shim keeps its submodule. Emit.var_text prints a use
     [Imp.Sub.f] (path [Imp; Sub], ml [p]) as [Imp.Sub.p] (its last branch, [qualify ec path p]); under (open Imp) the
     use [Sub.f] prints [Sub.p], the same module. So the check reads [Imp.Sub.p], never [Imp.p] *)
  Run.register "sql-check: a dotted item keeps its submodule in the checked shim name" (fun () ->
    let show = String.concat " | " in
    let run nli prog =
      let d = Testlib.temp_dir "nl-sp" "" in
      Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc nli);
      Testlib.run ~send:true ~file:(Filename.concat d "t.nl") prog
    in
    let codes nli prog =
      List.filter_map (fun (d : Nl.Diag.t) -> if Nl.Diag.is_error d then Some (d.code ^ " " ^ d.message) else None) (snd (run nli prog))
    in
    let imp m = Printf.sprintf "(import %s (ocaml \"x.nli\"))\n" m in
    let item n s = Printf.sprintf "(val %s : (-> int int) (shim %S))\n" n s in
    let refused what why = Printf.sprintf "send/forbidden-import %s is not importable; %s" what why in
    let https = "outbound HTTPS goes through Https, whose origins and header names are checked" in
    Run.eq ~show (codes (item "Domain.spawn" "spawn") (imp "Stdlib")) [ refused "Domain.spawn" "use Par (07 §6)" ];
    Run.eq ~show (codes (item "Tds_tls.wrap" "wrap") (imp "Nl_rt_tds")) [ refused "Nl_rt_tds.Tds_tls.wrap" https ];
    Run.eq ~show (codes (item "Client.get" "get") (imp "Cohttp_eio")) [ refused "Cohttp_eio.Client.get" https ];
    (* under (open Imp), the dotless reading keeps the submodule too *)
    Run.eq ~show (codes (item "Domain.spawn" "spawn") (imp "Stdlib" ^ "(open Stdlib)\n")) [ refused "Domain.spawn" "use Par (07 §6)" ];
    (* admitted: a dotted item whose submodule is admitted *)
    Run.eq ~show (codes "(val List.size : (-> (list int) int) (shim \"length\"))\n" (imp "Stdlib")) [];
    let mylib = imp "Mylib" in
    let prog = mylib ^ "(fn g ((n : int)) : int (Mylib.Sub.f n))\n" in
    Run.eq ~show (codes (item "Sub.f" "h") prog) [];
    (* the emitted text, on the admitted twin: the use path, then the shim *)
    let ml =
      match run (item "Sub.f" "h") prog with
      | Some f, _ -> (match Nl.Emit_file.file f with Ok o -> o.ml | Error ds -> failwith (Nl.Diag.code (List.hd ds)))
      | None, ds -> failwith (show (List.map Nl.Diag.code ds))
    in
    Run.contains ml "Mylib.Sub.h n")

let () =
  init_check ();
  init_mssql_check ();
  init_hints ();
  init_cmp ();
  init_derive ();
  init_sql_derive ();
  init_once ();
  init_raw_drivers ()

let () =
  Run.register "sql-nl: the kinds Sql.ro and Sql.read are phantoms that drop out at emission" (fun () ->
    let src = "(fn go ((c : (Sql.conn Sql.ro)) (q : (Sql.query unit unit Sql.read))) : (result (list unit) Sql.error) (borrow c) (Sql.fetch c q ()))\n" in
    match Nl.Emit_file.file ~runtime_checks:false (Testlib.tast_file ~name:"t" src) with
    | Error _ -> failwith "emit"
    | Ok o ->
        let has n = try ignore (Str.search_forward (Str.regexp_string n) o.ml 0); true with Not_found -> false in
        Run.eq (has "(c : Nl_rt_sql.conn)") true;
        Run.eq (has "(q : (unit, unit, unit) Nl_rt.Sql.query)") true;
        Run.eq (has "Sql.ro" || has "Sql.read") false)

(* Sql.ro and Sql.rw are sendable phantom kinds, so a (Sql.pool k) of either may sit in
   a (mutex ..) global and leave with_lock/swap_lock; (conn k), captures and every (Mssql.pool k) stay refused. *)
let install_or_keep ~ty ~params ~ctor =
  Printf.sprintf
    "(val blog-pool : (mutex (option %s)) (Mutex.new (lambda ((_ : unit)) None)))\n\
     (fn get-pool (%s) : (result %s Sql.error)\n\
    \  (lint-allow split-critical-section \"install-or-keep re-checks under the lock; a lost race drops an unopened lazy pool\")\n\
    \  (match (Mutex.with_lock blog-pool (lambda ((cur : (option %s))) cur))\n\
    \    ((Some p) (Ok p))\n\
    \    (None\n\
    \      (match %s\n\
    \        ((Error e) (Error e))\n\
    \        ((Ok fresh)\n\
    \          (Ok (Mutex.swap_lock blog-pool\n\
    \                (lambda ((cur : (option %s)))\n\
    \                  (match cur ((Some p) (tuple cur p)) (None (tuple (Some fresh) fresh)))))))))))\n"
    ty params ty ty ctor ty

let sql_params = "(net : Eio.net) (cfg : Sql.config)"

let () =
  Run.register "sql-nl: a (Sql.pool Sql.ro) global installs or keeps under the lock" (fun () ->
    Run.eq ~show (codes (install_or_keep ~ty:"(Sql.pool Sql.ro)" ~params:sql_params ~ctor:"(Sql.pool-read-only-lazy net cfg 3)")) []);
  Run.register "sql-nl: a (Sql.pool Sql.rw) global installs or keeps under the lock" (fun () ->
    Run.eq ~show (codes (install_or_keep ~ty:"(Sql.pool Sql.rw)" ~params:sql_params ~ctor:"(Sql.pool-lazy net cfg 3)")) []);
  (* an Mssql pool keeps the caller's switch in its opener (Nl_rt_mssql.pool_via), so it stays local
     whatever k is and may not leave a lock: a global pool would outlive the request switch *)
  Run.register "sql-nl: a (Mssql.pool Sql.ro) global is refused: the pool holds its caller's switch" (fun () ->
    let src =
      install_or_keep ~ty:"(Mssql.pool Sql.ro)" ~params:"(sw : Eio.sw) (net : Eio.net) (clock : Eio.clock) (cfg : Mssql.config)"
        ~ctor:"(Mssql.pool-read-only sw net clock cfg 3)"
    in
    Run.eq ~show (codes src) [ "send/lock-escape"; "send/lock-escape"; "send/unsendable-capture" ];
    Run.eq (List.exists (fun (d : Nl.Diag.t) -> has d.message "Mssql.pool") (Testlib.diags src)) true);
  Run.register "sql-nl: a swap_lock body that builds the pool still captures net and cfg" (fun () ->
    let src =
      "(val blog-pool : (mutex (option (Sql.pool Sql.ro))) (Mutex.new (lambda ((_ : unit)) None)))\n\
       (fn get-pool ((net : Eio.net) (cfg : Sql.config)) : (result (Sql.pool Sql.ro) Sql.error)\n\
      \  (Mutex.swap_lock blog-pool\n\
      \    (lambda ((cur : (option (Sql.pool Sql.ro))))\n\
      \      (match cur\n\
      \        ((Some p) (tuple cur (Ok p)))\n\
      \        (None (match (Sql.pool-read-only-lazy net cfg 3)\n\
      \                ((Ok p) (tuple (Some p) (Ok p)))\n\
      \                ((Error e) (tuple None (Error e)))))))))\n"
    in
    Run.eq ~show (codes src) [ "send/unsendable-capture" ];
    let d = List.hd (Testlib.diags src) in
    Run.eq (has d.message "captures net : Eio.net and cfg : Sql.config") true);
  Run.register "sql-nl: a with_lock that returns a (Sql.conn Sql.ro) still escapes the lock" (fun () ->
    let src =
      "(val gate : (mutex int) (Mutex.new (lambda ((_ : unit)) 0)))\n\
       (fn grab ((c : (Sql.conn Sql.ro))) : (Sql.conn Sql.ro) (Mutex.with_lock gate (lambda ((n : int)) c)))\n"
    in
    match List.filter (fun (d : Nl.Diag.t) -> d.code = "send/lock-escape") (Testlib.diags src) with
    | [ d ] -> Run.eq (has d.message "returns (Sql.conn Sql.ro), which is local (G-Local)") true
    | l -> failwith (Printf.sprintf "%d lock-escape diags: %s" (List.length l) (show (codes src))))
