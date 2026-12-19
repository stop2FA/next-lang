(* Nl.Sql_migrate, the pure half of nl-sql migrate: the file set, the GO and statement splitters, the
   batch classifier, the plan's refusals and warnings, the journal texts, the approval rule, and the apply
   and status protocols over a scripted operations record. Nothing connects. *)
module M = Nl.Sql_migrate
open M

let has hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let show_list l = "[" ^ String.concat "; " (List.map (Printf.sprintf "%S") l) ^ "]"
let kind (k : M.kind) = M.kind_text k

(* every diagnostic: at most 160 bytes, no trailing period *)
let ok_msg (d : Nl.Diag.t) =
  if String.length d.message > 160 then failwith ("over 160 B: " ^ d.message);
  if String.ends_with ~suffix:"." d.message then failwith ("trailing period: " ^ d.message)

let codes ds = List.map (fun (d : Nl.Diag.t) -> ok_msg d; d.code) ds
let messages ds = List.map (fun (d : Nl.Diag.t) -> ok_msg d; d.message) ds

let files l = match M.parse_files l with Ok fs -> fs | Error ds -> failwith (String.concat "; " (messages ds))
let one d = ok_msg d; (d.Nl.Diag.code, d.message)
let show_pair (c, m) = Printf.sprintf "(%S, %S)" c m

let plan dialect l =
  let p, ds = M.plan dialect (files l) in
  List.iter ok_msg ds;
  (p, ds)

let init () =
  Run.register "migrate: parse_files order, gaps, dupes" (fun () ->
    let fs = files [ ("002-b.sql", "select 2"); ("001-a.sql", "select 1"); ("003-c-d-9.sql", "") ] in
    Run.eq ~show:show_list (List.map (fun (f : M.file) -> f.name) fs) [ "001-a"; "002-b"; "003-c-d-9" ];
    Run.eq (List.map (fun (f : M.file) -> f.number) fs) [ 1; 2; 3 ];
    let refused l =
      match M.parse_files l with
      | Error ds -> List.map (fun d -> one d) ds
      | Ok _ -> failwith "expected a refusal"
    in
    Run.eq ~show:(fun l -> String.concat "; " (List.map show_pair l))
      (refused [ ("001-a.sql", ""); ("001-b.sql", "") ])
      [ ("sql/migration-order", "two files share the number 001") ];
    Run.eq ~show:(fun l -> String.concat "; " (List.map show_pair l))
      (refused [ ("001-a.sql", ""); ("004-d.sql", "") ])
      [ ("sql/migration-order", "no files for numbers 002–003") ];
    (* a run may start anywhere: the lowest given number need not be 1 *)
    Run.eq (List.length (files [ ("0005-e.sql", ""); ("0006-f.sql", "") ])) 2;
    List.iter
      (fun b ->
        match M.parse_files [ (b, "") ] with
        | Error [ d ] -> Run.eq ~show:Fun.id (fst (one d)) "sql/migration-name"
        | _ -> failwith ("name accepted: " ^ b))
      [ "1-a.sql"; "01-a.sql"; "001_a.sql"; "001-A.sql"; "001-.sql"; "001--a.sql"; "001-a.txt"; "001-a.SQL"; "001.sql"; "abc-a.sql";
        "001-a b.sql"; "001-" ^ String.make 200 'a' ^ ".sql"; "99999999999999999999999-a.sql" ];
    (* past 18 digits the number has its own message; 18 (and timestamp numbering) parse *)
    Run.eq ~show:(fun l -> String.concat "; " (List.map show_pair l))
      (refused [ ("1234567890123456789-a.sql", "") ])
      [ ("sql/migration-name", "`1234567890123456789-a.sql`: the number has more than 18 digits") ];
    Run.eq (List.map (fun (f : M.file) -> f.number) (files [ ("123456789012345678-a.sql", "") ])) [ 123456789012345678 ];
    Run.eq (List.map (fun (f : M.file) -> f.number) (files [ ("20260101120000-a.sql", "") ])) [ 20260101120000 ]);

  Run.register "migrate: checksum, BOM, encoding" (fun () ->
    let f = List.hd (files [ ("001-a.sql", "abc") ]) in
    Run.eq ~show:Fun.id f.sha256 "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    (* one leading UTF-8 BOM is stripped: from the text sent and from the checksum *)
    let g = List.hd (files [ ("001-a.sql", "\xef\xbb\xbfabc") ]) in
    Run.eq ~show:Fun.id g.bytes "abc";
    Run.eq ~show:Fun.id g.sha256 f.sha256;
    (* a line-ending change is a change *)
    let lf = List.hd (files [ ("001-a.sql", "select 1\n") ]) and crlf = List.hd (files [ ("001-a.sql", "select 1\r\n") ]) in
    Run.eq (lf.sha256 = crlf.sha256) false;
    match M.parse_files [ ("001-a.sql", "\xff\xfes\x00e\x00") ] with
    | Error [ d ] -> Run.eq ~show:show_pair (one d) ("sql/migration-encoding", "001-a: not UTF-8 (UTF-16? save it as UTF-8)")
    | _ -> failwith "UTF-16 accepted");

  Run.register "migrate: tsql_batches" (fun () ->
    let ok s = match M.tsql_batches s with Ok l -> l | Error d -> failwith (snd (one d)) in
    Run.eq ~show:show_list (ok "select 1\nGO\nselect 2") [ "select 1\n"; "select 2" ];
    Run.eq ~show:show_list (ok "select 1\nGO -- next\nselect 2\n") [ "select 1\n"; "select 2\n" ];
    Run.eq ~show:show_list (ok "select 1\ngo\t-- c\nselect 2") [ "select 1\n"; "select 2" ];
    Run.eq ~show:show_list (ok "select 1\r\nGO\r\nselect 2") [ "select 1\r\n"; "select 2" ];
    (* GO inside a string literal or a block comment is no split; comments inside a batch are kept *)
    Run.eq ~show:show_list (ok "select 'a\nGO\nb'") [ "select 'a\nGO\nb'" ];
    Run.eq ~show:show_list (ok "/* x\nGO\n*/ select 1 -- c\nGO") [ "/* x\nGO\n*/ select 1 -- c\n" ];
    Run.eq ~show:show_list (ok "select 1 as go") [ "select 1 as go" ];
    (* empty and comment-only batches are dropped *)
    Run.eq ~show:show_list (ok "GO\nselect 1\nGO\n\nGO\n-- c\nGO\n") [ "select 1\n" ];
    Run.eq ~show:show_list (ok "") [];
    let refused s = match M.tsql_batches s with Error d -> one d | Ok _ -> failwith ("accepted: " ^ s) in
    Run.eq ~show:show_pair (refused "select 1\nGO 5\n")
      ("sql/migration-batch", "`GO 5` repeats are not supported; write the statement five times or a loop");
    Run.eq ~show:show_pair (refused "select 1\n  go 12 -- c\nselect 2")
      ("sql/migration-batch", "`GO 12` repeats are not supported; write the statement 12 times or a loop");
    Run.eq ~show:show_pair (refused "select 1\nGO 0")
      ("sql/migration-batch", "`GO 0` is not a batch separator; write GO alone"));

  Run.register "migrate: pg_statements" (fun () ->
    Run.eq ~show:show_list (M.pg_statements "create table t (a int); insert into t values (1);")
      [ "create table t (a int)"; "insert into t values (1)" ];
    Run.eq ~show:show_list
      (M.pg_statements "select ';'; select $$a;b$$; select $q$;$q$ -- x;\n; select \"a;b\"; /* c; */ select 1")
      [ "select ';'"; "select $$a;b$$"; "select $q$;$q$ -- x;"; "select \"a;b\""; "/* c; */ select 1" ];
    Run.eq ~show:show_list (M.pg_statements "select E'a\\';b'; select (1;2)") [ "select E'a\\';b'"; "select (1;2)" ];
    Run.eq ~show:show_list
      (M.pg_statements "create function f() returns int language sql begin atomic select 1; select case when true then 2 end; end; select 3")
      [ "create function f() returns int language sql begin atomic select 1; select case when true then 2 end; end"; "select 3" ];
    Run.eq ~show:show_list (M.pg_statements " ; ;\n-- only a comment\n") []);

  (* batch kinds *)
  Run.register "migrate: batch_kind mssql" (fun () ->
    let k s = kind (M.batch_kind M.Mssql s) in
    List.iter
      (fun (s, want) -> Run.eq ~show:(fun x -> s ^ " -> " ^ x) (k s) want)
      [ ("alter table t add c int\nupdate t set c = 1", "mixed");
        ("alter table t add c int", "ddl");
        ("update t set c = 1 where id = 2", "dml");
        ("select a from t", "other");
        ("declare @n int; set @n = 1; print @n; exec p @a = 1", "other");
        ("alter table t add c int\nselect 1\nset xact_abort on", "ddl");
        ("create procedure p as begin update t set a = 1; insert into u values (1) end", "module");
        ("create procedure p as begin update t set a = 1 end\nupdate t set a = 2", "mixed");
        ("create procedure p as begin update t set a = 1 end;", "module");
        ("create or alter procedure p @a int = 1 with execute as owner as begin if @a = 1 begin delete from t end end", "module");
        ("create proc p as update t set a = 1", "module");
        ("create view v as select a from t", "module");
        ("create view v as select a from t\nupdate t set a = 1", "mixed");
        ("create function f(@a int) returns int as begin declare @r int; set @r = case when @a = 1 then 1 else 0 end; return @r end", "module");
        ("create trigger tr on t after insert, update as begin update t set a = 1 end", "module");
        ("alter trigger tr on t after delete as begin begin try delete from u end try begin catch print 'x' end catch end", "module");
        ("update t set a = 1\ncreate procedure p as select 1", "mixed");
        ("set xact_abort on\ncreate procedure p as select 1", "mixed");
        ("alter table t add constraint fk foreign key (u) references u (id) on delete cascade on update no action", "ddl");
        ("grant select, insert, update on t to r", "other");
        ("deny delete on t to r", "other");
        ("if not exists (select 1 from sys.columns where name = 'c') begin alter table t add c int end", "ddl");
        ("exec('update t set c = 1')", "other");
        ("alter table t add c int\nexec sp_executesql N'update t set c = 1'", "ddl");
        ("update statistics t", "other");
        ("create index i on t (a) with (online = on)", "ddl");
        ("insert into t (a) select b from u", "dml");
        ("merge into t using u on t.id = u.id when matched then update set a = u.a when not matched then insert (a) values (u.a);", "dml");
        ("begin update t set a = 1 end", "dml");
        ("select backup from t", "other");
        (* transaction control *)
        ("begin tran\nupdate t set a = 1\ncommit", "tx-control (begin tran)");
        ("begin transaction", "tx-control (begin transaction)");
        ("save tran s", "tx-control (save tran)");
        ("rollback", "tx-control (rollback)");
        ("update t set a = 1; commit", "tx-control (commit)");
        ("begin try update t set a = 1 end try begin catch rollback end catch", "tx-control (rollback)");
        (* one per non-transactional family *)
        ("create database d", "nontx (create database)");
        ("alter database d set recovery simple", "nontx (alter database)");
        ("drop database d", "nontx (drop database)");
        ("backup database d to disk = 'x'", "nontx (backup)");
        ("backup log d to disk = 'x'", "nontx (backup)");
        ("restore database d from disk = 'x'", "nontx (restore)");
        ("reconfigure", "nontx (reconfigure)");
        ("exec sp_configure 'x', 1; reconfigure with override", "nontx (reconfigure)");
        ("create fulltext catalog c", "nontx (create fulltext)");
        ("alter fulltext index on t enable", "nontx (alter fulltext)");
        ("drop fulltext index on t", "nontx (drop fulltext)");
        (* use switches the session's database; implicit_transactions (and ansi_defaults,
           which sets it), on or off, in any option list *)
        ("use Dev", "nontx (use)");
        ("USE [Dev]", "nontx (use)");
        ("set nocount on\nuse Dev\nselect 1", "nontx (use)");
        ("select a from t option (use hint ('FORCE_LEGACY_CARDINALITY_ESTIMATION'))", "other");
        ("set implicit_transactions on", "tx-control (set implicit_transactions)");
        ("set implicit_transactions off", "tx-control (set implicit_transactions)");
        ("SET IMPLICIT_TRANSACTIONS ON\ncreate table t (a int)", "tx-control (set implicit_transactions)");
        ("set xact_abort, implicit_transactions on", "tx-control (set implicit_transactions)");
        ("set ansi_defaults on", "tx-control (set ansi_defaults)");
        ("set xact_abort on\nset nocount on\nupdate t set a = 1", "dml");
        (* a body of begin try … end catch with no outer begin … end is one module *)
        ("create procedure p as begin try update t set a = 1 end try begin catch throw end catch", "module");
        ("create trigger tr on t after insert as begin try update t set a = 1 end try begin catch print 'x' end catch", "module");
        ("create procedure p as begin try begin try update t set a = 1 end try begin catch print 'i' end catch end try begin catch throw end catch", "module");
        ("create procedure p as begin try update t set a = 1 end try begin catch throw end catch\nupdate t set a = 2", "mixed") ]);

  Run.register "migrate: batch_kind pg" (fun () ->
    let k s = kind (M.batch_kind M.Pg s) in
    List.iter
      (fun (s, want) -> Run.eq ~show:(fun x -> s ^ " -> " ^ x) (k s) want)
      [ ("create table t (a int);", "ddl");
        ("update t set a = 1 where id = 2;", "dml");
        (* one transaction on Postgres: the mix is legal, the plan does not refuse it *)
        ("alter table t add c int; update t set c = 1;", "mixed");
        ("select 1;", "other");
        ("create function f() returns trigger language plpgsql as $$ begin update t set a = 1; commit; end $$;", "module");
        ("create or replace function f() returns int language sql begin atomic update t set a = 1; select 1; end;", "module");
        ("create view v as select a from t;", "module");
        ("insert into t values (1) on conflict (a) do update set b = 1;", "dml");
        ("create policy p on t for update using (true);", "ddl");
        ("alter table t add constraint fk foreign key (u) references u (id) on delete cascade;", "ddl");
        ("select a from t for no key update;", "other");
        ("alter type mood add value 'meh';", "ddl");
        ("create index i on t (a);", "ddl");
        ("cluster t using i;", "other");
        ("copy t from '/x';", "other");
        ("reindex table t;", "other");
        (* the file's own transaction control *)
        ("begin; create table t (a int); commit;", "tx-control (begin)");
        ("create table t (a int); commit;", "tx-control (commit)");
        ("start transaction;", "tx-control (start transaction)");
        ("rollback;", "tx-control (rollback)");
        ("end;", "tx-control (end)");
        ("abort;", "tx-control (abort)");
        ("savepoint s;", "tx-control (savepoint)");
        ("prepare transaction 'x';", "tx-control (prepare transaction)");
        (* one per non-transactional family *)
        ("create index concurrently i on t (a);", "nontx (create index concurrently)");
        ("create unique index concurrently i on t (a);", "nontx (create index concurrently)");
        ("drop index concurrently i;", "nontx (drop index concurrently)");
        ("reindex table concurrently t;", "nontx (reindex concurrently)");
        ("reindex (verbose) database d;", "nontx (reindex database)");
        ("reindex system d;", "nontx (reindex system)");
        ("vacuum;", "nontx (vacuum)");
        ("vacuum (analyze) t;", "nontx (vacuum)");
        ("create database d;", "nontx (create database)");
        ("drop database d;", "nontx (drop database)");
        ("create tablespace s location '/x';", "nontx (create tablespace)");
        ("drop tablespace s;", "nontx (drop tablespace)");
        ("alter system set work_mem = '1MB';", "nontx (alter system)");
        ("create subscription s connection 'x' publication p;", "nontx (create subscription)");
        ("alter subscription s refresh publication;", "nontx (alter subscription)");
        ("drop subscription s;", "nontx (drop subscription)");
        ("cluster;", "nontx (cluster)");
        ("cluster verbose;", "nontx (cluster)");
        ("commit prepared 'x';", "nontx (commit prepared)");
        ("rollback prepared 'x';", "nontx (rollback prepared)");
        ("discard all;", "nontx (discard all)");
        ("copy t from stdin;", "nontx (copy … from stdin)");
        ("copy t (a) to stdout with csv;", "nontx (copy … to stdout)");
        (* a session setting outlives the file's transaction; set local ends with it *)
        ("set search_path to app, public;", "nontx (set search_path)");
        ("SET search_path = '';", "nontx (set search_path)");
        ("set session search_path to app;", "nontx (set search_path)");
        ("set role app_owner;", "nontx (set role)");
        ("set session role app_owner;", "nontx (set role)");
        ("set session authorization app_owner;", "nontx (set session authorization)");
        ("create table t (a int);\nset search_path to app;\n", "nontx (set search_path)");
        ("set local search_path to app;\ncreate table t (a int);", "ddl");
        ("set local role app_owner;", "other");
        ("set local session authorization app_owner;", "other");
        ("set statement_timeout = 0;", "other");
        ("update t set search_path = 1 where id = 2;", "dml") ]);

  Run.register "migrate: plan refusals" (fun () ->
    let refusals dialect text = List.map one (snd (plan dialect [ ("001-x.sql", text) ])) in
    let show l = String.concat "; " (List.map show_pair l) in
    (* refused on MSSQL, legal on Postgres *)
    let mixed_batch = "alter table t add c int\nGO\nalter table t add d int\nupdate t set d = 1\n" in
    Run.eq ~show (refusals M.Mssql mixed_batch)
      [ ("sql/migration-mix", "batch 2 of 001-x mixes `alter table` with `update`; SQL Server compiles a batch as one unit — split with GO") ];
    Run.eq ~show (refusals M.Pg "alter table t add c int;\nalter table t add d int;\nupdate t set d = 1;\n") [];
    (* a procedure whose body updates is not refused; a statement after its body is *)
    Run.eq ~show (refusals M.Mssql "create procedure p as begin update t set a = 1 end\nGO\nupdate t set a = 2\n") [];
    Run.eq ~show (refusals M.Mssql "create procedure p as begin update t set a = 1 end\nupdate t set a = 2\n")
      [ ( "sql/migration-mix",
          "batch 1 of 001-x puts `update t` after `create procedure`; a module definition must be alone in its batch — split with GO" ) ];
    Run.eq ~show (refusals M.Mssql "alter table t add c int\nGO\nupdate t set c = 1\ncreate view v as select c from t\n")
      [ ( "sql/migration-mix",
          "batch 2 of 001-x puts `create view` after `update t`; a module definition must be first in its batch — split with GO" ) ];
    Run.eq ~show (refusals M.Pg "create table t (a int);\ncommit;\n")
      [ ("sql/migration-tx", "001-x: the file controls its own transaction; the runner wraps each file — remove `commit`") ];
    Run.eq ~show (refusals M.Mssql "begin tran\nupdate t set a = 1\ncommit tran\n")
      [ ("sql/migration-tx", "001-x: the file controls its own transaction; the runner wraps each file — remove `begin tran`") ];
    Run.eq ~show (refusals M.Pg "vacuum;\n")
      [ ("sql/migration-nontx", "001-x: `vacuum` cannot run inside a transaction; apply it by hand") ];
    Run.eq ~show (refusals M.Mssql "backup database d to disk = 'x'\n")
      [ ("sql/migration-nontx", "001-x: `backup` cannot run inside a transaction; apply it by hand") ];
    Run.eq ~show (refusals M.Mssql "select 1\nGO 5\n")
      [ ("sql/migration-batch", "001-x: `GO 5` repeats are not supported; write the statement five times or a loop") ];
    (* use and set: refusals with wordings of their own *)
    Run.eq ~show (refusals M.Mssql "USE [Dev]\nGO\ncreate table t (a int)\n")
      [ ("sql/migration-nontx", "001-x: `use` switches databases inside the run; the journal row would be written elsewhere") ];
    Run.eq ~show (refusals M.Pg "set search_path to app;\ncreate table t (a int);\n")
      [ ("sql/migration-nontx", "001-x: `set search_path`: a session setting outlives the file's transaction; use `set local`") ];
    Run.eq ~show (refusals M.Pg "set session authorization app_owner;\n")
      [ ("sql/migration-nontx", "001-x: `set session authorization`: a session setting outlives the file's transaction; use `set local`") ];
    Run.eq ~show (refusals M.Pg "set local search_path to app;\ncreate table t (a int);\n") [];
    Run.eq ~show (refusals M.Mssql "set implicit_transactions on\nGO\ncreate table t (a int)\n")
      [ ("sql/migration-tx", "001-x: the file controls its own transaction; the runner wraps each file — remove `set implicit_transactions`") ];
    (* the unwrapped try/catch body is no mix; a DML batch after GO is still fine *)
    Run.eq ~show
      (refusals M.Mssql "create procedure p as begin try update t set a = 1 end try begin catch throw end catch\nGO\nupdate t set a = 2\n")
      [];
    Run.eq ~show
      (refusals M.Mssql "create trigger tr on t after insert as begin try update t set a = 1 end try begin catch print 'x' end catch\n")
      [];
    (let p, _ = plan M.Mssql [ ("001-x.sql", "create procedure p as begin try update t set a = 1 end try begin catch throw end catch\nGO\nupdate t set a = 2\n") ] in
     Run.eq ~show:show_list (List.map (fun (b : M.batch) -> kind b.kind) (snd (List.hd p.files))) [ "module"; "dml" ]);
    (* the plan carries its refusals; warnings are not refusals *)
    let p, _ = plan M.Mssql [ ("001-x.sql", mixed_batch) ] in
    Run.eq (List.length p.refusals) 1;
    let p, ds = plan M.Pg [ ("001-x.sql", "alter type mood add value 'meh';") ] in
    Run.eq p.refusals [];
    Run.eq ~show (List.map one ds)
      [ ("sql/migration-enum-value", "001-x: `alter type … add value`: the new value is usable only from the next migration") ];
    Run.eq (List.map (fun (d : Nl.Diag.t) -> d.severity) ds) [ Nl.Diag.Warning ]);

  Run.register "migrate: backfill counter" (fun () ->
    let updates ?(tbl = "dbo.items") n = List.init n (fun i -> Printf.sprintf "update %s set rank = 'a' where id = %d" tbl i) in
    let warn dialect sts = List.map one (snd (plan dialect [ ("001-x.sql", String.concat "\n" sts) ])) in
    let show l = String.concat "; " (List.map show_pair l) in
    let fired = [ ("sql/migration-backfill", "001-x: 21 literal-keyed updates of `items`; backfill from a query, not a snapshot") ] in
    Run.eq ~show (warn M.Mssql (updates 21)) fired;
    Run.eq ~show (warn M.Mssql (updates 20)) [];
    (* two tables, eleven each: neither fires *)
    Run.eq ~show (warn M.Mssql (updates 11 @ updates ~tbl:"orders" 11)) [];
    (* quoted and bracketed names count as one table; Postgres too *)
    Run.eq ~show (warn M.Mssql (updates 11 @ updates ~tbl:"[Items]" 10)) fired;
    Run.eq ~show (warn M.Pg (List.map (fun s -> s ^ ";") (updates ~tbl:"items" 10 @ updates ~tbl:"\"items\"" 11))) fired;
    (* a parameter or a column is not a literal key *)
    Run.eq ~show (warn M.Mssql (List.init 30 (fun _ -> "update items set a = 1 where id = @id"))) [];
    Run.eq ~show (warn M.Mssql (List.init 30 (fun _ -> "update items set a = b from items c join u on u.id = c.id"))) [];
    (* a case ... end in the set list does not hide the where *)
    Run.eq ~show (warn M.Mssql (List.init 21 (fun i -> Printf.sprintf "update items set a = case when b = 1 then 2 else 3 end where id = N'%d'" i)))
      fired);

  Run.register "migrate: plan text" (fun () ->
    let p, ds =
      plan M.Mssql
        [ ("001-create.sql", "create table t (a int);");
          ("002-procs.sql", "create procedure p as begin update t set a = 1 end\nGO\nupdate t set a = 2\nGO\nselect 1\n");
          ("003-empty.sql", "-- nothing yet\n") ]
    in
    (* a statement-free file is refused (sql/migration-empty) and still listed with 0 batches *)
    Run.eq ~show:show_list (List.map (fun d -> snd (one d)) ds) [ "003-empty: the file has no statement" ];
    let sha n = String.sub (fst (List.nth p.files n)).sha256 0 12 in
    Run.eq ~show:Fun.id (M.plan_text p)
      (Printf.sprintf "001-create  sha256:%s  1 batch: ddl\n002-procs  sha256:%s  3 batches: module, dml, other\n003-empty  sha256:%s  0 batches\n"
         (sha 0) (sha 1) (sha 2));
    let p, _ = plan M.Pg [ ("001-a.sql", "create table t (a int);\nupdate t set a = 1;\n") ] in
    Run.eq ~show:Fun.id (M.plan_text p) (Printf.sprintf "001-a  sha256:%s  1 batch: mixed\n" (String.sub (fst (List.hd p.files)).sha256 0 12)));

  Run.register "migrate: journal texts" (fun () ->
    Run.eq ~show:Fun.id (M.journal_ddl M.Pg)
      "create table if not exists nl_migrations (name text primary key, sha256 text not null, env text not null, applied_at timestamptz not null default now(), approver text, batches int not null)";
    Run.eq ~show:Fun.id (M.journal_ddl M.Mssql)
      "if object_id(N'dbo.nl_migrations') is null create table dbo.nl_migrations (name nvarchar(200) not null primary key, sha256 nvarchar(64) not null, env nvarchar(16) not null, applied_at datetimeoffset not null default sysdatetimeoffset(), approver nvarchar(400) null, batches int not null)";
    Run.eq ~show:Fun.id (M.journal_exists_query M.Pg) "select to_regclass('nl_migrations') is not null";
    Run.eq ~show:Fun.id (M.journal_exists_query M.Mssql) "select case when object_id(N'dbo.nl_migrations') is null then 0 else 1 end";
    Run.eq ~show:Fun.id (M.journal_select M.Pg) "select name, sha256, env, approver, batches from nl_migrations order by name";
    Run.eq ~show:Fun.id (M.journal_select M.Mssql) "select name, sha256, env, approver, batches from dbo.nl_migrations order by name";
    let row : M.row = { name = "001-a"; sha256 = "ab"; env = "prod"; approver = Some "APPROVE sha256:cd"; batches = 2 } in
    Run.eq (M.journal_insert M.Pg ~database:"Prod" row)
      ( "insert into nl_migrations (name, sha256, env, approver, batches) values ($1, $2, $3, $4, $5)",
        [ M.Text "001-a"; Text "ab"; Text "prod"; Text "APPROVE sha256:cd"; Int 2 ] );
    (* the guard throws, inside the file's transaction, when the session left the configured
       database (@p6) or the runner's single transaction level *)
    let mtext, mvalues = M.journal_insert M.Mssql ~database:"Prod" { row with approver = None } in
    Run.eq ~show:Fun.id mtext
      "if db_name() <> @p6 or @@trancount <> 1 throw 50000, N'nl_migrations: database or transaction changed during apply', 1; insert into dbo.nl_migrations (name, sha256, env, approver, batches) values (@p1, @p2, @p3, @p4, @p5)";
    Run.eq mvalues [ M.Text "001-a"; Text "ab"; Text "prod"; Null; Int 2; Text "Prod" ];
    (* the runtime's rewrite renumbers by first use; every name keeps its own value and type *)
    let q =
      Nl_rt.Sql.mssql_write_query mtext (fun () -> []) [] Nl_rt.Sql.no_rows (fun (_ : string) : unit option -> None)
    in
    Run.eq ~show:show_list (List.sort compare (Nl_rt.Sql.param_names q)) [ "p1"; "p2"; "p3"; "p4"; "p5"; "p6" ];
    Run.eq (Nl.Sql_text.tsql_refusal mtext) None;
    (* the texts are the server's own: they pass the lexers' own checks *)
    Run.eq (Nl.Sql_text.tsql_refusal (M.journal_ddl M.Mssql)) None;
    Run.eq (Nl.Sql_text.read_head (M.journal_select M.Pg)) true);

  Run.register "migrate: approval and environment" (fun () ->
    let secret = "ticket-4711 the-secret-value" in
    let getenv = function "APPROVE" -> Some secret | "EMPTY" -> Some "" | _ -> None in
    let show = function Ok (Some s) -> "Ok " ^ s | Ok None -> "Ok None" | Error d -> "Error " ^ show_pair (one d) in
    Run.eq ~show (M.approval ~env:"prod" ~approval_env:None ~getenv)
      (Error (Nl.Diag.make ~code:"sql/migration-approval" ~span:{ Nl.Loc.dummy with file = "<migrate>" } ~path:[]
                "production migrations need a recorded approval: --approval-env VAR"));
    Run.eq ~show (M.approval ~env:"dev" ~approval_env:None ~getenv) (Ok None);
    let hex = Digestif.SHA256.(to_hex (digest_string secret)) in
    let results =
      [ M.approval ~env:"prod" ~approval_env:(Some "APPROVE") ~getenv; M.approval ~env:"dev" ~approval_env:(Some "APPROVE") ~getenv;
        M.approval ~env:"prod" ~approval_env:(Some "UNSET") ~getenv; M.approval ~env:"prod" ~approval_env:(Some "EMPTY") ~getenv ]
    in
    Run.eq ~show (List.nth results 0) (Ok (Some ("APPROVE sha256:" ^ hex)));
    Run.eq ~show (List.nth results 1) (Ok (Some ("APPROVE sha256:" ^ hex)));
    (match List.nth results 2 with Error d -> Run.eq ~show:show_pair (one d) ("sql/migration-approval", "UNSET is unset or empty") | _ -> failwith "unset");
    (match List.nth results 3 with Error d -> Run.eq ~show:show_pair (one d) ("sql/migration-approval", "EMPTY is unset or empty") | _ -> failwith "empty");
    (* the value never appears: not in a result, not in a message, explanation or JSON *)
    List.iter
      (fun r ->
        let text =
          match r with
          | Ok s -> Option.value s ~default:""
          | Error (d : Nl.Diag.t) -> d.message ^ d.explanation ^ Yojson.Safe.to_string (Nl.Diag.to_json d)
        in
        if has text "secret" || has text "4711" then failwith ("the approval value leaked: " ^ text))
      results;
    let env r = match r with Ok () -> "Ok" | Error d -> "Error " ^ show_pair (one d) in
    Run.eq ~show:env (M.env_allowed ~env:"dev" ~under_test:true)
      (Error (Nl.Diag.make ~code:"sql/migration-env" ~span:{ Nl.Loc.dummy with file = "<migrate>" } ~path:[] "under nl test only --env test runs"));
    Run.eq ~show:env (M.env_allowed ~env:"prod" ~under_test:true)
      (Error (Nl.Diag.make ~code:"sql/migration-env" ~span:{ Nl.Loc.dummy with file = "<migrate>" } ~path:[] "under nl test only --env test runs"));
    Run.eq ~show:env (M.env_allowed ~env:"test" ~under_test:true) (Ok ());
    Run.eq ~show:env (M.env_allowed ~env:"prod" ~under_test:false) (Ok ()));

  (* a scripted operations record that logs each call; [fail_exec k] fails the k-th exec_batch *)
  let fake ?(exists = true) ?(rows = []) ?(fail_exec = 0) ?(err = "Invalid column name 'c'.") ?(fail_commit = false)
      ?(fail_rollback = false) () =
    let log = ref [] and n = ref 0 in
    let say s = log := s :: !log in
    let ops : M.ops =
      { journal_exists = (fun () -> say "journal_exists"; Ok exists);
        create_journal = (fun () -> say "create_journal"; Ok ());
        read_journal = (fun () -> say "read_journal"; Ok rows);
        (* the runtime's transaction, scripted: begin, the body, then commit or (on the body's error) rollback *)
        with_tx =
          (fun body ->
            say "begin";
            match body () with
            | Ok () -> say "commit"; if fail_commit then Error "could not serialize access" else Ok ()
            | Error e -> say "rollback"; if fail_rollback then Error "connection lost" else Error e);
        exec_batch =
          (fun t ->
            incr n;
            say ("exec " ^ String.trim t);
            if !n = fail_exec then Error err else Ok None);
        insert_row =
          (fun r ->
            say (Printf.sprintf "insert %s %s %s %s %d" r.name (String.sub r.sha256 0 8) r.env (Option.value r.approver ~default:"-") r.batches);
            Ok ()) }
    in
    (ops, fun () -> List.rev !log)
  in
  let three () =
    fst (plan M.Mssql [ ("001-a.sql", "create table t (a int)"); ("002-b.sql", "alter table t add c int\nGO\nupdate t set c = 1"); ("003-c.sql", "select 1") ])
  in
  let sha8 (p : M.plan) n = String.sub (fst (List.nth p.files n)).sha256 0 8 in
  let row (p : M.plan) ?(env = "dev") ?sha n : M.row =
    let f = fst (List.nth p.files n) in
    { name = f.name; sha256 = Option.value sha ~default:f.sha256; env; approver = None; batches = 1 }
  in
  let show_log = show_list in
  let show_r = function
    | Ok (r : M.report) -> Printf.sprintf "Ok applied %s skipped %s" (show_list r.applied) (show_list r.skipped)
    | Error d -> "Error " ^ show_pair (one d)
  in

  Run.register "migrate: apply happy path order" (fun () ->
    let p = three () in
    let ops, log = fake ~exists:false () in
    Run.eq ~show:show_r (M.apply ops ~env:"dev" ~approver:None p) (Ok { applied = [ "001-a"; "002-b"; "003-c" ]; skipped = [] });
    Run.eq ~show:show_log (log ())
      [ "journal_exists"; "create_journal"; "read_journal";
        "begin"; "exec create table t (a int)"; "insert 001-a " ^ sha8 p 0 ^ " dev - 1"; "commit";
        "begin"; "exec alter table t add c int"; "exec update t set c = 1"; "insert 002-b " ^ sha8 p 1 ^ " dev - 2"; "commit";
        "begin"; "exec select 1"; "insert 003-c " ^ sha8 p 2 ^ " dev - 1"; "commit" ];
    (* an existing journal: no create; an applied file is skipped; the approver is recorded *)
    let ops, log = fake ~rows:[ row p ~env:"prod" 0 ] () in
    Run.eq ~show:show_r (M.apply ops ~env:"prod" ~approver:(Some "APPROVE sha256:ab") p)
      (Ok { applied = [ "002-b"; "003-c" ]; skipped = [ "001-a" ] });
    Run.eq ~show:show_log (log ())
      [ "journal_exists"; "read_journal";
        "begin"; "exec alter table t add c int"; "exec update t set c = 1"; "insert 002-b " ^ sha8 p 1 ^ " prod APPROVE sha256:ab 2"; "commit";
        "begin"; "exec select 1"; "insert 003-c " ^ sha8 p 2 ^ " prod APPROVE sha256:ab 1"; "commit" ]);

  (* a failing second batch rolls back, records nothing, runs nothing after *)
  Run.register "migrate: apply failing batch rolls back" (fun () ->
    let p = three () in
    let ops, log = fake ~rows:[ row p 0 ] ~fail_exec:2 () in
    Run.eq ~show:show_r (M.apply ops ~env:"dev" ~approver:None p)
      (Error
         (Nl.Diag.make ~code:"sql/migration-failed" ~span:{ Nl.Loc.dummy with file = "002-b.sql" } ~path:[]
            "002-b: batch 2 failed: Invalid column name 'c'"));
    Run.eq ~show:show_log (log ())
      [ "journal_exists"; "read_journal"; "begin"; "exec alter table t add c int"; "exec update t set c = 1"; "rollback" ];
    (* through with_tx: a failed rollback is named; a refused commit is the transaction's failure, nothing after it runs *)
    let ops, _ = fake ~rows:[ row p 0 ] ~fail_exec:2 ~fail_rollback:true () in
    Run.eq ~show:show_r (M.apply ops ~env:"dev" ~approver:None p)
      (Error
         (Nl.Diag.make ~code:"sql/migration-failed" ~span:{ Nl.Loc.dummy with file = "002-b.sql" } ~path:[]
            "002-b: batch 2 failed: Invalid column name 'c' (rollback failed too)"));
    let ops, log = fake ~rows:[ row p 0 ] ~fail_commit:true () in
    Run.eq ~show:show_r (M.apply ops ~env:"dev" ~approver:None p)
      (Error
         (Nl.Diag.make ~code:"sql/migration-failed" ~span:{ Nl.Loc.dummy with file = "002-b.sql" } ~path:[]
            "002-b: transaction failed: could not serialize access"));
    Run.eq ~show:show_log (log ())
      [ "journal_exists"; "read_journal"; "begin"; "exec alter table t add c int"; "exec update t set c = 1";
        "insert 002-b " ^ sha8 p 1 ^ " dev - 2"; "commit" ];
    (* a long server message is clipped; the message stays within 160 bytes *)
    let ops, _ = fake ~fail_exec:1 ~err:(String.make 400 'x' ^ "\nline two") () in
    match M.apply ops ~env:"dev" ~approver:None p with
    | Error d ->
        ok_msg d;
        Run.eq (has d.message "\n") false;
        Run.eq (String.starts_with ~prefix:"001-a: batch 1 failed: xxx" d.message) true
    | Ok _ -> failwith "applied");

  Run.register "migrate: apply refusals run nothing" (fun () ->
    let p = three () in
    let refused ?(env = "dev") ?approver ?(rows = []) ?(plan = p) want =
      let ops, log = fake ~rows () in
      (match M.apply ops ~env ~approver plan with
       | Error d -> Run.eq ~show:show_pair (one d) want
       | Ok _ -> failwith ("applied; wanted " ^ snd want));
      if List.mem "begin" (log ()) then failwith ("began: " ^ snd want);
      log ()
    in
    (* the journal rows *)
    ignore (refused ~rows:[ row p ~env:"prod" 0 ] ("sql/migration-env", "journal says prod; you said dev"));
    Run.eq ~show:show_log (refused ~env:"prod" ("sql/migration-approval", "production migrations need a recorded approval: --approval-env VAR")) [];
    ignore (refused ~rows:[ row p ~sha:(String.make 64 '0') 0 ] ("sql/migration-changed", "001-a changed since it was applied; write a new migration"));
    ignore
      (refused ~rows:[ { name = "000-z"; sha256 = "x"; env = "dev"; approver = None; batches = 1 } ]
         ("sql/migration-missing", "000-z is recorded but has no file; pass every migration file"));
    ignore (refused ~rows:[ row p 1 ] ("sql/migration-order", "001-a is pending but 002-b is applied; renumber it after 002"));
    (* a refused plan: nothing at all *)
    let bad, _ = plan M.Mssql [ ("001-x.sql", "alter table t add c int\nupdate t set c = 1") ] in
    Run.eq ~show:show_log
      (refused ~plan:bad
         ("sql/migration-mix", "batch 1 of 001-x mixes `alter table` with `update`; SQL Server compiles a batch as one unit — split with GO"))
      [];
    (* a line-ending-only change says so *)
    let crlf, _ = plan M.Pg [ ("001-a.sql", "create table t (a int);\r\n") ] in
    let lf_sha = Digestif.SHA256.(to_hex (digest_string "create table t (a int);\n")) in
    ignore
      (refused ~plan:crlf ~rows:[ { name = "001-a"; sha256 = lf_sha; env = "dev"; approver = None; batches = 1 } ]
         ("sql/migration-changed", "001-a changed since it was applied (line endings only); restore them or write a new migration"));
    (* an operation error is a failure, never a quiet default *)
    let ops, _ = fake () in
    let ops = { ops with read_journal = (fun () -> Error "permission denied for table nl_migrations") } in
    Run.eq ~show:show_r (M.apply ops ~env:"dev" ~approver:None p)
      (Error
         (Nl.Diag.make ~code:"sql/migration-failed" ~span:{ Nl.Loc.dummy with file = "nl_migrations" } ~path:[]
            "cannot read the journal: permission denied for table nl_migrations")));

  Run.register "migrate: status" (fun () ->
    let p = three () in
    let show = function Ok r -> "Ok " ^ M.status_text r | Error d -> "Error " ^ show_pair (one d) in
    let ops, log = fake ~exists:false () in
    Run.eq ~show (M.status ops ~env:"dev" p)
      (Ok { journal = false; entries = [ ("001-a", Pending); ("002-b", Pending); ("003-c", Pending) ] });
    Run.eq ~show:show_log (log ()) [ "journal_exists" ];
    (match M.status ops ~env:"dev" p with
     | Ok r -> Run.eq ~show:Fun.id (M.status_text r) "no journal; nothing applied\npending: 001-a, 002-b, 003-c\n"
     | Error _ -> failwith "status");
    let zero = String.make 64 '0' in
    let ops, log =
      fake ~rows:[ row p 0; row p ~sha:zero 1; { name = "000-z"; sha256 = "x"; env = "dev"; approver = None; batches = 1 } ] ()
    in
    (match M.status ops ~env:"dev" p with
     | Ok r ->
         Run.eq ~show:Fun.id (M.status_text r)
           (Printf.sprintf
              "applied: 001-a (sha ok), 002-b (SHA MISMATCH: file %s…, recorded 00000000…)\npending: 003-c\nmissing: 000-z (recorded, no file)\n"
              (sha8 p 1))
     | Error d -> failwith (snd (one d)));
    Run.eq ~show:show_log (log ()) [ "journal_exists"; "read_journal" ];
    let ops, _ = fake ~rows:[ row p 1 ] () in
    (match M.status ops ~env:"dev" p with
     | Ok r ->
         Run.eq ~show:Fun.id (M.status_text r)
           "applied: 002-b (sha ok)\npending: 003-c\nlate: 001-a (below an applied number; renumber it)\n"
     | Error d -> failwith (snd (one d)));
    let ops, _ = fake ~rows:[ row p ~env:"prod" 0 ] () in
    Run.eq ~show (M.status ops ~env:"dev" p)
      (Error (Nl.Diag.make ~code:"sql/migration-env" ~span:{ Nl.Loc.dummy with file = "nl_migrations" } ~path:[] "journal says prod; you said dev"));
    let ops, _ = fake () in
    let ops = { ops with journal_exists = (fun () -> Error "connection refused") } in
    Run.eq ~show (M.status ops ~env:"dev" p)
      (Error
         (Nl.Diag.make ~code:"sql/migration-failed" ~span:{ Nl.Loc.dummy with file = "nl_migrations" } ~path:[]
            "cannot check for the journal: connection refused")));

  (* gaps, set statements, permission lists, DDL heads *)
  Run.register "migrate: gaps and malformed file names" (fun () ->
    let show l = String.concat "; " (List.map show_pair l) in
    let order l = match M.parse_files l with Error ds -> List.map one ds | Ok _ -> [] in
    (* one diagnostic per gap, in constant time for a timestamp-sized gap *)
    Run.eq ~show (order [ ("001-a.sql", ""); ("003-c.sql", "") ]) [ ("sql/migration-order", "no file for number 002") ];
    Run.eq ~show (order [ ("001-a.sql", ""); ("099-z.sql", "") ]) [ ("sql/migration-order", "no files for numbers 002–098") ];
    Run.eq ~show (order [ ("0006-a.sql", ""); ("0008-b.sql", "") ]) [ ("sql/migration-order", "no file for number 0007") ];
    Run.eq ~show (order [ ("20260101120000-x.sql", ""); ("20260101130000-y.sql", "") ])
      [ ("sql/migration-order", "no files for numbers 20260101120001–20260101129999") ];
    Run.eq ~show (order [ ("1-a.sql", ""); ("001-a.sql", ""); ("1000-b.sql", "") ])
      [ ("sql/migration-name", "`1-a.sql`: a migration file is NNN-name.sql (three or more digits, a dash, then a-z, 0-9 and dashes)");
        ("sql/migration-order", "no files for numbers 002–999") ];
    (* set <option> on|off is a whole statement *)
    let k s = kind (M.batch_kind M.Mssql s) in
    List.iter
      (fun (s, want) -> Run.eq ~show:(fun x -> s ^ " -> " ^ x) (k s) want)
      [ ("alter table t add c int\nset nocount on\nupdate t set c = 1", "mixed");
        ("set nocount on\nupdate t set c = 1", "dml");
        ("set identity_insert dbo.t on\ninsert into dbo.t (id) values (1)\nset identity_insert dbo.t off", "dml");
        ("set xact_abort, ansi_nulls on\ndelete from t where id = 1", "dml");
        ("alter table t add c int\nset nocount on", "ddl");
        (* permission lists hold no head; truncate and grant mix with DML *)
        ("grant create procedure, create view to r", "other");
        ("deny create table, create view to r", "other");
        ("revoke create function from r", "other");
        ("truncate table t\ninsert into t values (1)", "dml");
        ("insert into t values (1)\ngrant select on t to r", "dml");
        ("grant select on t to r\ncreate view v as select 1", "mixed") ];
    let refusals dialect text = List.map one (snd (plan dialect [ ("001-x.sql", text) ])) in
    Run.eq ~show (refusals M.Mssql "alter table t add c int\nset nocount on\nupdate t set c = 1\n")
      [ ("sql/migration-mix", "batch 1 of 001-x mixes `alter table` with `update`; SQL Server compiles a batch as one unit — split with GO") ];
    Run.eq ~show (refusals M.Mssql "grant create procedure, create view to r\n") [];
    Run.eq ~show (refusals M.Mssql "truncate table lookup\ninsert into lookup (a) values (1)\n") [];
    (* the backfill counter sees an update after a set statement, and stops at one *)
    let fired = [ ("sql/migration-backfill", "001-x: 21 literal-keyed updates of `items`; backfill from a query, not a snapshot") ] in
    Run.eq ~show (refusals M.Mssql (String.concat "\n" (List.init 21 (fun i -> Printf.sprintf "set nocount on\nupdate items set a = 1 where id = %d" i)))) fired;
    Run.eq ~show
      (refusals M.Mssql (String.concat "\n" (List.init 21 (fun i -> Printf.sprintf "update items set a = 1\nset nocount on\nselect a from u where id = %d" i))))
      [];
    (* detach partition concurrently is non-transactional *)
    Run.eq ~show:Fun.id (kind (M.batch_kind M.Pg "alter table t detach partition p concurrently;")) "nontx (alter table … detach partition concurrently)";
    Run.eq ~show:Fun.id (kind (M.batch_kind M.Pg "alter table t detach partition p;")) "ddl";
    (* names are clipped to 40 bytes inside messages, so the message keeps its tail *)
    let long = "001-" ^ String.make 100 'a' in
    match List.map one (snd (plan M.Pg [ (long ^ ".sql", "vacuum;") ])) with
    | [ (c, m) ] ->
        Run.eq ~show:Fun.id c "sql/migration-nontx";
        Run.eq (String.ends_with ~suffix:"cannot run inside a transaction; apply it by hand" m) true;
        Run.eq (has m (String.sub long 0 30)) true;
        Run.eq (has m long) false
    | l -> failwith (show l));

  (* sql/migration-lex and -empty refusals, set option lists, the clipped batch name in a -batch message *)
  Run.register "migrate: lex and empty refusals" (fun () ->
    let show l = String.concat "; " (List.map show_pair l) in
    let refusals dialect text = List.map one (snd (plan dialect [ ("001-x.sql", text) ])) in
    let lex = [ ("sql/migration-lex", "001-x: unterminated string or comment at end of file") ] in
    List.iter
      (fun (d, t) -> Run.eq ~show:(fun x -> t ^ " -> " ^ show x) (refusals d t) lex)
      [ (M.Pg, "create table t (a int);\n/* never closed\n");
        (M.Pg, "insert into t values ('open);\n");
        (M.Pg, "create function f() returns int language sql as $$ select 1;\n");
        (M.Pg, "select \"open from t;\n");
        (M.Mssql, "create table t (a int)\nGO\n/* swallows\nGO\nupdate t set a = 1\n");
        (M.Mssql, "insert into t values (N'open)\n");
        (M.Mssql, "select [open from t\n") ];
    (* a line comment at the end of the file, closed comments and strings: no refusal *)
    List.iter
      (fun (d, t) -> Run.eq ~show:(fun x -> t ^ " -> " ^ show x) (refusals d t) [])
      [ (M.Pg, "create table t (a int); -- trailing comment");
        (M.Pg, "insert into t values ('it''s'); /* c */");
        (M.Mssql, "create table t (a int)\n-- trailing comment");
        (M.Mssql, "insert into t values (N'it''s') /* c */\nGO\n") ];
    (* the lexed file gets no batches *)
    let p, _ = plan M.Pg [ ("001-x.sql", "select 1; /* open") ] in
    Run.eq (List.map (fun (_, bs) -> List.length bs) p.files) [ 0 ];
    (* -empty: a file with no statement, an MSSQL batch before a GO with none *)
    let empty_file = [ ("sql/migration-empty", "001-x: the file has no statement") ] in
    Run.eq ~show (refusals M.Pg "-- a comment only\n") empty_file;
    Run.eq ~show (refusals M.Pg "  ;\n/* c */ ;\n") empty_file;
    Run.eq ~show (refusals M.Pg "") empty_file;
    Run.eq ~show (refusals M.Mssql "-- a comment only\n") empty_file;
    Run.eq ~show (refusals M.Mssql "create table t (a int)\nGO\n-- nothing here\nGO\nupdate t set a = 1\n")
      [ ("sql/migration-empty", "001-x: batch 2 has no statement") ];
    Run.eq ~show (refusals M.Mssql "-- header\nGO\ncreate table t (a int)\n") [ ("sql/migration-empty", "001-x: batch 1 has no statement") ];
    (* a file ending in GO (and a comment after it) is no empty batch *)
    Run.eq ~show (refusals M.Mssql "create table t (a int)\nGO\n-- end\n") [];
    Run.eq ~show (refusals M.Mssql "create table t (a int)\nGO\nupdate t set a = 1\nGO\n") [];
    (* the set option list: options joined by [,]; two bare words in a row are no option list *)
    let k s = kind (M.batch_kind M.Mssql s) in
    Run.eq ~show:Fun.id (k "set dateformat dmy\ncreate index i on t (a)\nupdate t set a = 1") "mixed";
    Run.eq ~show:Fun.id (k "set statistics io, time on\nupdate t set a = 1") "dml";
    Run.eq ~show:Fun.id (k "set identity_insert [dbo].[t] on\ninsert into dbo.t (id) values (1)") "dml";
    Run.eq ~show:Fun.id (k "set language us_english\nupdate t set a = 1") "dml";
    (* the -batch message clips the file name to 40 bytes *)
    let long = "001-" ^ String.make 100 'b' in
    match List.map one (snd (plan M.Mssql [ (long ^ ".sql", "select 1\nGO 5\n") ])) with
    | [ (c, m) ] ->
        Run.eq ~show:Fun.id c "sql/migration-batch";
        Run.eq (has m long) false;
        Run.eq (String.ends_with ~suffix:"write the statement five times or a loop" m) true
    | l -> failwith (show l));

  (* a name over 200 bytes is refused by its length; a `;`-only MSSQL batch
     has no statement, as on Postgres *)
  Run.register "migrate: long names and `;`-only batches" (fun () ->
    let show l = String.concat "; " (List.map show_pair l) in
    let long = "001-" ^ String.make 197 'a' ^ ".sql" in
    (match M.parse_files [ (long, "select 1;") ] with
     | Error [ d ] ->
         Run.eq ~show:Fun.id (fst (one d)) "sql/migration-name";
         Run.eq (String.ends_with ~suffix:"a migration file name is at most 200 bytes (this one is 205)" d.message) true
     | _ -> failwith "a 205-byte name");
    (* 200 bytes exactly is a name *)
    Run.eq (List.length (files [ ("001-" ^ String.make 192 'a' ^ ".sql", "select 1;") ])) 1;
    let refusals dialect text = List.map one (snd (plan dialect [ ("001-x.sql", text) ])) in
    Run.eq ~show (refusals M.Mssql "select 1\nGO\n;\n") [ ("sql/migration-empty", "001-x: batch 2 has no statement") ];
    Run.eq ~show (refusals M.Mssql ";\n") [ ("sql/migration-empty", "001-x: the file has no statement") ];
    Run.eq ~show (refusals M.Mssql " ; ;\nGO\n") [ ("sql/migration-empty", "001-x: the file has no statement") ];
    Run.eq ~show (refusals M.Pg ";\n") [ ("sql/migration-empty", "001-x: the file has no statement") ];
    (* tsql_batches drops a `;`-only batch like an empty one *)
    Run.eq ~show:show_list (match M.tsql_batches "select 1\nGO\n;\nGO\nselect 2\n" with Ok bs -> List.map String.trim bs | Error _ -> []) [ "select 1"; "select 2" ]);

  (* the CLI's pure validation (nl-sql migrate apply|status): approval, then the test marker, then the plan; nothing
     before it connects *)
  Run.register "migrate: preflight order approval, marker, plan" (fun () ->
    let bad = [ ("001-x.sql", "select 1\nGO 5\n") ] and good = [ ("001-x.sql", "create table t (a int)\n") ] in
    let getenv = function "OK_APPROVAL" -> Some "ticket 4711" | _ -> None in
    let pre ?(mode = `Apply) ?approval_env ~under_test env inputs =
      match M.preflight ~mode ~env ~approval_env ~password_env:"PW" ~getenv ~under_test M.Mssql inputs with
      | Error ds -> List.map (fun d -> fst (one d)) ds
      | Ok (a, _, _) -> [ "ok " ^ Option.value a ~default:"-" ]
    in
    let show = show_list in
    (* prod without --approval-env under the marker with a refused plan: the approval comes first *)
    Run.eq ~show (pre ~under_test:true "prod" bad) [ "sql/migration-approval" ];
    (* the approval variable is never the password variable (its unsalted hash would be
       journaled), refused first, for any env *)
    (match M.preflight ~mode:`Apply ~env:"dev" ~approval_env:(Some "PW") ~password_env:"PW" ~getenv:(fun _ -> Some "pw")
             ~under_test:false M.Mssql good with
     | Error [ d ] ->
         Run.eq ~show:show_pair (one d) ("sql/migration-approval", "the approval variable must not be the password variable")
     | _ -> failwith "the password variable accepted as the approval");
    Run.eq ~show (pre ~approval_env:"PW" ~under_test:true "test" bad) [ "sql/migration-approval" ];
    (* approved, under the marker: the marker before the plan *)
    Run.eq ~show (pre ~approval_env:"OK_APPROVAL" ~under_test:true "prod" bad) [ "sql/migration-env" ];
    Run.eq ~show (pre ~under_test:true "dev" bad) [ "sql/migration-env" ];
    (* then the plan's refusals *)
    Run.eq ~show (pre ~under_test:true "test" bad) [ "sql/migration-batch" ];
    Run.eq ~show (pre ~under_test:false "dev" bad) [ "sql/migration-batch" ];
    Run.eq ~show (pre ~under_test:false "dev" [ ("1-x.sql", "") ]) [ "sql/migration-name" ];
    (* status needs no approval; the approval is recorded hashed, never the value *)
    Run.eq ~show (pre ~mode:`Status ~under_test:false "prod" good) [ "ok -" ];
    Run.eq ~show (pre ~mode:`Status ~under_test:true "prod" good) [ "sql/migration-env" ];
    match pre ~approval_env:"OK_APPROVAL" ~under_test:false "prod" good with
    | [ r ] ->
        Run.eq (String.starts_with ~prefix:"ok OK_APPROVAL sha256:" r) true;
        Run.eq (has r "4711") false
    | l -> failwith (show l));

  (* nl-sql describe's column-list parsers in Nl.Sql_describe_text *)
  Run.register "migrate: describe column parsers" (fun () ->
    let show = show_list in
    let b = Nl.Sql_describe_text.bracketed and p = Nl.Sql_describe_text.pg_columns in
    Run.eq ~show (b "[a]]b]") [ "a]b" ];
    Run.eq ~show (b "[a[b]") [ "a[b" ];
    Run.eq ~show (b "[a][b]") [ "a"; "b" ];
    Run.eq ~show (b "[a,b][c]") [ "a,b"; "c" ];
    Run.eq ~show (b "") [];
    Run.eq ~show (b "[a][open") [ "a" ];
    Run.eq ~show (b "x[a]") [];
    Run.eq ~show (p "") [];
    Run.eq ~show (p "id") [ "id" ];
    Run.eq ~show (p "a\031b,c\031expr") [ "a"; "b,c"; "expr" ]);

  Run.register "migrate: codes registered" (fun () ->
    List.iter
      (fun (c, sev) ->
        match Nl.Codes.lookup ("sql/migration-" ^ c) with
        | Nl.Codes.Sql, s, e when s = sev && e <> "" -> ()
        | _ -> failwith c)
      [ ("name", Nl.Codes.Error); ("encoding", Error); ("order", Error); ("batch", Error); ("mix", Error); ("nontx", Error); ("tx", Error);
        ("changed", Error); ("missing", Error); ("env", Error); ("approval", Error); ("failed", Error); ("lex", Error);
        ("empty", Error); ("backfill", Warning);
        ("enum-value", Warning) ])
