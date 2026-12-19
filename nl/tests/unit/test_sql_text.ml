(* the compiler's copy of the SQL lexer, Nl.Sql_text — @name placeholders rewritten to $N, skipped
   strings/identifiers/comments/dollar quotes, write keywords, like parameters *)
module S = Nl.Sql_text

let show_list l = "[" ^ String.concat "; " l ^ "]"
let show_rw (t, ns) = Printf.sprintf "(%S, %s)" t (show_list ns)
let show_opt = function None -> "None" | Some s -> Printf.sprintf "Some %S" s
let show_ph l = show_list (List.map (fun (n, i, j) -> Printf.sprintf "(%S, %d, %d)" n i j) l)

let init () =
  Run.register "sql-text: skip classes" (fun () ->
    Run.eq ~show:show_rw
      (S.rewrite
         "select '@a', \"@b\", x -- @c\n /* @d /* @e */ */ , $$@f$$, $q$@g$q$ from t where y = @h::int and z @> @i")
      ( "select '@a', \"@b\", x -- @c\n /* @d /* @e */ */ , $$@f$$, $q$@g$q$ from t where y = $1::int and z @> $2",
        [ "h"; "i" ] ));
  Run.register "sql-text: repeated and prefix" (fun () ->
    Run.eq ~show:show_rw
      (S.rewrite "where a = @d or b = @d and c = @dd")
      ("where a = $1 or b = $1 and c = $2", [ "d"; "dd" ]));
  Run.register "sql-text: dotted and optional" (fun () ->
    Run.eq ~show:show_list
      (snd (S.rewrite "and @session.role is true and x = @accountid?"))
      [ "session.role"; "accountid?" ];
    Run.eq ~show:show_ph (S.placeholders "x = @a and @a") [ ("a", 4, 6); ("a", 11, 13) ]);
  Run.register "sql-text: operators" (fun () ->
    Run.eq ~show:show_ph (S.placeholders "a @> b, c <@ d, e @@ f, g @? h") []);
  Run.register "sql-text: dollar positional" (fun () ->
    Run.eq (S.has_dollar_positional "where a = $1") true;
    Run.eq (S.has_dollar_positional "select $$ $1 $$") false;
    Run.eq (S.first_positional "select '$3' /* $4 */ from t where a = $12 and b = $2") (Some "$12");
    Run.eq (S.first_positional "select $$ $1 $$") None);
  Run.register "sql-text: write keyword" (fun () ->
    Run.eq ~show:show_opt (S.write_keyword "select * from t") None;
    Run.eq ~show:show_opt (S.write_keyword "SELECT 1; INSERT into t values (1)") (Some "insert");
    Run.eq ~show:show_opt (S.write_keyword "select \"delete\" from t") None;
    Run.eq ~show:show_opt (S.write_keyword "select insert_log()") None;
    Run.eq ~show:show_opt (S.write_keyword "with x as (delete from t returning 1) select * from x") (Some "delete");
    Run.eq ~show:show_opt (S.write_keyword "select 'update'") None);
  (* the row-locking clauses are reads *)
  Run.register "sql-text: row locks" (fun () ->
    Run.eq ~show:show_opt (S.write_keyword "select * from t where id = @id for update") None;
    Run.eq ~show:show_opt (S.write_keyword "select * from t where id = @id for no key update") None;
    Run.eq ~show:show_opt (S.write_keyword "select * from t where id = @id for share skip locked") None;
    Run.eq ~show:show_opt (S.write_keyword "select * from t where id = @id for key share") None;
    Run.eq ~show:show_opt (S.write_keyword "update t set x = 1") (Some "update");
    Run.eq ~show:show_opt (S.write_keyword "select 1; update t set x = 1") (Some "update");
    Run.eq ~show:show_opt (S.write_keyword "lock table t") (Some "lock"));
  Run.register "sql-text: like params" (fun () ->
    Run.eq ~show:show_list
      (S.like_params "where u like @p || '%' and v ilike @q and w similar to @r and x = @s")
      [ "p"; "q"; "r" ];
    (* a cast stays in the operand chain; a function call does not *)
    Run.eq ~show:show_list (S.like_params "where u like @p::text || '%'") [ "p" ];
    Run.eq ~show:show_list (S.like_params "where u like '%' || @p::text") [ "p" ];
    Run.eq ~show:show_list (S.like_params "where u like lower(@p)") [];
    (* an escape clause marks the pattern escaped (Sql.escape-like); without one it is reported *)
    Run.eq ~show:show_list (S.like_params "where u like @p escape '\\'") [];
    Run.eq ~show:show_list (S.like_params "where u like @p || '%' escape '\\' and v like @q") [ "q" ];
    Run.eq ~show:show_list (S.like_params "where u LIKE @p ESCAPE '!'") [];
    Run.eq ~show:show_list (S.like_params "where u like @p") [ "p" ]);
  (* the statement's mode and a write's target table, for nl-sql describe *)
  Run.register "sql-text: statement" (fun () ->
    let show = function `Read -> "read" | `Write None -> "write" | `Write (Some t) -> "write " ^ t | `Other -> "other" in
    Run.eq ~show (S.statement "select * from t for update") `Read;
    Run.eq ~show (S.statement "INSERT INTO Orders (a) values (@a) on conflict do nothing") (`Write (Some "orders"));
    Run.eq ~show (S.statement "update only blog.posts set x = 1") (`Write (Some "blog.posts"));
    Run.eq ~show (S.statement "delete from only t where a = 1") (`Write (Some "t"));
    (* a quoted target keeps its quotes, which to_regclass reads exactly *)
    Run.eq ~show (S.statement "delete from \"T\"") (`Write (Some "\"T\""));
    Run.eq ~show (S.statement "insert into blog.\"Orders\" values (1)") (`Write (Some "blog.\"Orders\""));
    Run.eq ~show (S.statement "with x as (delete from t returning 1) select * from x") (`Write None);
    Run.eq ~show (S.statement "with x as (select 1 from u for update) insert into t select * from x") (`Write (Some "t"));
    Run.eq ~show (S.statement "merge into t using u on true when matched then do nothing") (`Write None);
    Run.eq ~show (S.statement "select 'delete', \"update\" from t") `Read);

  (* a read is an allow-list of statement heads; statement's third case is neither *)
  Run.register "sql-text: read head" (fun () ->
    let yes = [ "select 1"; "SELECT * from t where id = @id for update"; "values (1), (2)"; "table t"; "show search_path";
                "explain select 1"; "explain delete from t"; "explain (format json) select 1"; "with x as (select 1) select * from x";
                "with recursive x (n) as (select 1 union all select n + 1 from x) select n from x"; "select 1;";
                "select lock from t" ] in
    let no = [ "begin"; "commit"; "rollback"; "start transaction"; "set default_transaction_read_only = off"; "reset all"; "discard all";
               "notify c"; "listen c"; "prepare p as select 1"; "execute p"; "deallocate p"; "savepoint s"; "call f()"; "do $$ begin end $$";
               "copy t to stdout"; "select * into stolen from accounts"; "with x as (select 1) select * into t from x";
               "explain analyze delete from t"; "explain analyse select 1"; "explain (analyze) delete from t"; "explain (costs off, analyze true) select 1";
               "with x as (select 1) insert into t select * from x"; "with x as (delete from t returning 1) select * from x";
               "select 1; delete from t"; "insert into t values (1)"; "update t set a = 1"; "delete from t"; "merge into t using u on true when matched then do nothing";
               "truncate t"; "create table t (a int)"; "alter table t add b int"; "drop table t"; "grant all on t to u"; "revoke all on t from u";
               "lock table t"; "vacuum t"; "refresh materialized view v"; "reindex table t"; "cluster t"; "set role admin"; "" ] in
    List.iter (fun s -> if not (S.read_head s) then failwith ("not a read: " ^ s)) yes;
    List.iter (fun s -> if S.read_head s then failwith ("a read: " ^ s)) no;
    let show = function `Read -> "read" | `Write None -> "write" | `Write (Some t) -> "write " ^ t | `Other -> "other" in
    Run.eq ~show (S.statement "begin") `Other;
    Run.eq ~show (S.statement "select * into t from u") `Other;
    Run.eq ~show (S.statement "set role admin") `Other;
    Run.eq ~show (S.statement "explain delete from t") `Read;
    Run.eq ~show (S.statement "explain analyze delete from t") (`Write (Some "t"));
    Run.eq ~show (S.statement "with x as (select 1) insert into t select * from x") (`Write (Some "t"));
    Run.eq ~show (S.statement "call f()") (`Write None));
  (* a number stops before e' (an escape string, as Postgres before 15 reads it) *)
  Run.register "sql-text: number before escape string" (fun () ->
    let show l = show_list (List.map (function S.Word w -> "W " ^ w | S.Lit -> "L" | S.Quoted q -> "Q " ^ q | S.Op o -> "O " ^ o | S.Param (p, _, _) -> "P " ^ p | S.Positional p -> "$ " ^ p) l) in
    Run.eq ~show (S.tokens "select 1e'x'") [ S.Word "select"; S.Lit; S.Lit ];
    Run.eq ~show (S.tokens "select 1e5, 2.5E3") [ S.Word "select"; S.Lit; S.Op ","; S.Lit ];
    Run.eq ~show:show_ph (S.placeholders "select 1e'\\' -- ' , @y\n") [ ("y", 20, 22) ]);

  (* [counted]: an insert, update, delete or merge, after any CTEs, with no returning clause *)
  Run.register "sql-text: counted" (fun () ->
    let yes = [ "insert into t values (@a)"; "update t set a = @a where id = @id"; "delete from t where id = @id";
      "merge into t using s on t.id = s.id when matched then delete"; "with w as (select 1) update t set a = 1";
      "WITH RECURSIVE w(n) AS (select 1), v AS MATERIALIZED (select 2) DELETE FROM t"; "insert into t select * from (select 1) x";
      "insert into t (a) values (@a) on conflict (a) do update set a = excluded.a"; "delete t where id = @id";
      "with w as (select ')' as s) update t set a = 1" ] in
    let no = [ "insert into t values (@a) returning id"; "with w as (update t set a = 1 returning 1) select count(*) from w";
      "create table t (a int)"; "call p(@x)"; "select * from t"; "truncate t"; "with w as (select 1)"; "with w as select 1 update t set a = 1";
      ""; "with w as (select 1) update t set a = 1 returning a";
      "UPDATE t SET a = 1 Returning id" ] in
    List.iter (fun s -> if not (S.counted s) then failwith ("should count: " ^ s)) yes;
    List.iter (fun s -> if S.counted s then failwith ("should not count: " ^ s)) no);

  (* the T-SQL lexer twin, its kinds and counted *)
  Run.register "sql-text: tsql placeholders and kinds" (fun () ->
    let kind = function `Read -> "read" | `Write -> "write" | `Batch -> "batch" | `Ddl -> "ddl" | `Refused r -> "refused " ^ r in
    let names s = List.map (fun (p, _, _) -> p) (S.tsql_placeholders s) in
    let s = "select [name] from [t] where id=@id" in
    Run.eq ~show:show_list (names s) [ "id" ];
    Run.eq ~show:kind (S.tsql_kind s) `Read;
    let s = "declare @n int; set @n = @count; if @n > 0 begin select a from t end" in
    Run.eq ~show:show_list (names s) [ "count" ];
    Run.eq ~show:show_list (S.tsql_locals s) [ "n" ];
    Run.eq ~show:kind (S.tsql_kind s) `Batch;
    Run.eq ~show:show_list (names "select @@rowcount, @@identity where a = @a") [ "a" ];
    let s = "insert into t (a) output inserted.id values (@a)" in
    Run.eq ~show:kind (S.tsql_kind s) `Write;
    Run.eq (S.tsql_counted s) false;
    Run.eq ~show:kind (S.tsql_kind "update t set a=@a") `Write;
    Run.eq (S.tsql_counted "update t set a=@a") true;
    Run.eq ~show:show_list (names "update t set a=@a") [ "a" ];
    let refused s = match S.tsql_kind s with `Refused _ -> () | k -> failwith (s ^ ": " ^ kind k) in
    refused "select 1\nGO\nselect 2";
    refused "set nocount on; select 1";
    refused "select * from #t";
    refused "begin tran; update t set a = 1; commit";
    List.iter (fun s -> Run.eq ~show:kind (S.tsql_kind s) `Ddl) [ "create table t (a int)"; "drop table t"; "select a into t2 from t" ];
    Run.eq ~show:show_rw (S.tsql_rewrite "where id=@id and n=@id") ("where id=@p1 and n=@p1", [ "id" ]));
  Run.register "sql-text: tsql skip classes and statements" (fun () ->
    let kind = function `Read -> "read" | `Write -> "write" | `Batch -> "batch" | `Ddl -> "ddl" | `Refused r -> "refused " ^ r in
    Run.eq ~show:show_rw
      (S.tsql_rewrite "select N'it''s @a', [we@ird], \"@q\" -- @c\n /* @d /* @e */ */ from t where x = @b and y = @b")
      ("select N'it''s @a', [we@ird], \"@q\" -- @c\n /* @d /* @e */ */ from t where x = @p1 and y = @p1", [ "b" ]);
    Run.eq ~show:show_list (List.map (fun (p, _, _) -> p) (S.tsql_placeholders "exec p @x = @y, @z = 1")) [ "y" ];
    List.iter (fun s -> Run.eq ~show:(fun k -> s ^ ": " ^ kind k) (S.tsql_kind s) `Read)
      [ "select case when a = 1 then 'x' else 'y' end from t with (nolock)"; "with c as (select 1 as a) select a from c";
        "select top 5 with ties a from t order by a"; "select a from t union all select b from u" ];
    List.iter (fun s -> Run.eq ~show:(fun k -> s ^ ": " ^ kind k) (S.tsql_kind s) `Write)
      [ "insert into t (a) select b from u"; "delete from t where id = @id;"; "insert into t default values";
        "merge into t using u on t.id = u.id when matched then update set a = u.a when not matched then insert (a) values (u.a);" ];
    List.iter (fun s -> Run.eq ~show:(fun k -> s ^ ": " ^ kind k) (S.tsql_kind s) `Batch)
      [ "insert into t values (1) select 1"; "update t set a = 1 select @@rowcount"; "select 1; select 2"; "exec p @a = 1"; "" ];
    Run.eq (S.tsql_counted "merge into t using u on t.id = u.id when matched then delete output $action;") false;
    Run.eq (S.tsql_counted "declare @n int; update t set a = 1") false);

  (* the @params declaration text, @pN by list order *)
  Run.register "sql-text: declare_params" (fun () ->
    let show_r = function Ok s -> "Ok " ^ s | Error e -> "Error " ^ e in
    let one t = S.declare_params [ ("x", t) ] in
    List.iter
      (fun (t, want) -> Run.eq ~show:show_r (one t) (Ok ("@p1 " ^ want)))
      [ (S.Bit, "bit"); (S.Int S.I1, "tinyint"); (S.Int S.I2, "smallint"); (S.Int S.I4, "int"); (S.Int S.I8, "bigint");
        (S.Float S.F4, "real"); (S.Float S.F8, "float"); (S.Decimal (19, 4), "decimal(19,4)"); (S.Decimal (19, 2), "decimal(19,2)");
        (S.Nvarchar None, "nvarchar(max)"); (S.Nvarchar (Some 40), "nvarchar(40)"); (S.Varchar None, "varchar(max)");
        (S.Varchar (Some 8), "varchar(8)"); (S.Guid, "uniqueidentifier"); (S.Date, "date"); (S.Datetime2 7, "datetime2(7)");
        (S.Datetimeoffset 6, "datetimeoffset(6)"); (S.Varbinary None, "varbinary(max)"); (S.Varbinary (Some 16), "varbinary(16)") ];
    Run.eq ~show:show_r
      (S.declare_params [ ("a", S.Int S.I4); ("b", S.Nvarchar None); ("c", S.Decimal (19, 4)) ])
      (Ok "@p1 int,@p2 nvarchar(max),@p3 decimal(19,4)");
    Run.eq ~show:show_r (S.declare_params []) (Ok "");
    Run.eq ~show:show_r
      (S.declare_params [ ("a", S.Bit); ("geo", S.Unsupported "Geo.point") ])
      (Error "parameter `geo` has the type `Geo.point`, which has no SQL Server parameter type"));

  (* GO followed by a comment, =- after a formal, grant/revoke/deny *)
  Run.register "sql-text: tsql GO comments, =- formals and grant/revoke/deny" (fun () ->
    let kind = function `Read -> "read" | `Write -> "write" | `Batch -> "batch" | `Ddl -> "ddl" | `Refused r -> "refused " ^ r in
    let names s = List.map (fun (p, _, _) -> p) (S.tsql_placeholders s) in
    (* GO then only a -- comment is still a line-alone GO *)
    List.iter
      (fun s -> match S.tsql_kind s with `Refused r when String.starts_with ~prefix:"`GO`" r -> () | k -> failwith (s ^ ": " ^ kind k))
      [ "select 1\nGO -- next batch\nselect 2"; "select 1\nGO--x\nselect 2"; "select 1\n  go 2 -- twice\n" ];
    Run.eq ~show:kind (S.tsql_kind "select 1 as go -- c\n") `Read;
    (* =- is = then -: @a is an exec formal *)
    Run.eq ~show:show_list (names "exec p @a=-1") [];
    Run.eq ~show:show_list (names "exec p @a=-@b, @c =+ 2, @d=~@e") [ "b"; "e" ];
    Run.eq ~show:show_list (names "select * from t where a=-@a") [ "a" ];
    (* grant/revoke/deny are DDL *)
    List.iter (fun s -> Run.eq ~show:(fun k -> s ^ ": " ^ kind k) (S.tsql_kind s) `Ddl)
      [ "grant select on t to u"; "revoke select on t from u"; "deny select on t to u" ];
    (* a tab before the comment after GO; `=-` lexes as one operator token and the formal rule tests the
       token's first character, so a blank before or after it changes nothing and an operator that starts with
       anything else (`!=-`) leaves a placeholder *)
    (match S.tsql_kind "select 1\ngo\t-- c\nselect 2" with `Refused r when String.starts_with ~prefix:"`GO`" r -> () | k -> failwith ("go\\t--: " ^ kind k));
    Run.eq ~show:show_list (names "exec p @a =-1") [];
    Run.eq ~show:show_list (names "exec p @a=- 1") [];
    Run.eq ~show:show_list (names "exec p @a!=-1") [ "a" ];
    Run.eq ~show:show_list (names "select 1 from t where @a!=-1") [ "a" ];
    Run.eq ~show:(function Ok s -> "Ok " ^ s | Error e -> "Error " ^ e) (S.declare_params [ ("a", S.Datetime2 0) ]) (Ok "@p1 datetime2(0)"));

  (* set implicit_transactions is refused; the declare_params Error text is clipped *)
  Run.register "sql-text: tsql implicit_transactions refusal and clipped declare_params errors" (fun () ->
    let kind = function `Read -> "read" | `Write -> "write" | `Batch -> "batch" | `Ddl -> "ddl" | `Refused r -> "refused " ^ r in
    let want =
      "`set implicit_transactions` or `set ansi_defaults` leaves later writes uncommitted on a pooled connection: use `Mssql.transaction`"
    in
    List.iter
      (fun s -> Run.eq ~show:(fun k -> s ^ ": " ^ kind k) (S.tsql_kind s) (`Refused want))
      [ "set implicit_transactions on; update t set a = 1"; "SET IMPLICIT_TRANSACTIONS ON"; "Set   Implicit_Transactions\n off";
        "update t set a = 1\nset /* c */ implicit_transactions on"; "set\timplicit_transactions on";
        (* the whole option list up to on/off; ansi_defaults turns implicit transactions on *)
        "SET ANSI_DEFAULTS ON"; "SET XACT_ABORT, IMPLICIT_TRANSACTIONS ON"; "set ansi_nulls, ansi_defaults off; select 1" ];
    (match S.tsql_kind "SET XACT_ABORT, NOCOUNT ON; update t set a = 1" with
     | `Refused r when String.starts_with ~prefix:"`set nocount`" r -> ()
     | k -> failwith ("set list with nocount: " ^ kind k));
    (* an option list without those words, and a column of that name in an update, are no refusal *)
    Run.eq ~show:kind (S.tsql_kind "SET XACT_ABORT ON") `Batch;
    Run.eq ~show:kind (S.tsql_kind "SET XACT_ABORT, ANSI_NULLS ON; select 1") `Batch;
    Run.eq ~show:kind (S.tsql_kind "update t set nocount = 1") `Write;
    Run.eq (String.length want <= 160) true;
    (* a column or variable of that name is no refusal *)
    Run.eq ~show:kind (S.tsql_kind "select implicit_transactions from t") `Read;
    let long = String.make 300 'n' in
    (match S.declare_params [ ("a", S.Bit); (long, S.Unsupported "Geo.point") ] with
     | Error e ->
         Run.eq (String.length e <= 160) true;
         Run.eq (String.ends_with ~suffix:"..." e) true;
         Run.eq (String.starts_with ~prefix:"parameter `nnn" e) true
     | Ok s -> failwith ("expected Error, got " ^ s));
    (* a cut never splits a UTF-8 sequence *)
    match S.declare_params [ (String.concat "" (List.init 100 (fun _ -> "\xc3\xa9")), S.Unsupported "x") ] with
    | Error e ->
        (* "parameter `" is 11 bytes, then whole two-byte sequences, then "..." *)
        Run.eq (String.length e <= 160) true;
        Run.eq ((String.length e - 14) mod 2) 0
    | Ok s -> failwith ("expected Error, got " ^ s));

  (* a line-alone GO carries the offset of its G and its repeat count,
     1 when absent; the splitter of Sql_migrate slices batches from it *)
  Run.register "sql-text: tsql Tgo offset and count" (fun () ->
    let gos s = List.filter_map (function S.Tgo (o, c) -> Some (o, c) | _ -> None) (S.tsql_tokens s) in
    let show l = String.concat "; " (List.map (fun (o, c) -> Printf.sprintf "(%d, %d)" o c) l) in
    Run.eq ~show (gos "select 1\nGO\nselect 2") [ (9, 1) ];
    Run.eq ~show (gos "GO") [ (0, 1) ];
    Run.eq ~show (gos "select 1\nGO 5\n") [ (9, 5) ];
    Run.eq ~show (gos "select 1\n  go 2 -- twice\n") [ (11, 2) ];
    Run.eq ~show (gos "select 1\ngo\t-- c\nselect 2\nGo\n") [ (9, 1); (26, 1) ];
    Run.eq ~show (gos "select 1\r\nGO 3\r\n") [ (10, 3) ];
    Run.eq ~show (gos "select 1\nGO 99999999999999999999999\n") [ (9, 0) ];
    Run.eq ~show (gos "select 'x\nGO\n' as go\n/*\nGO\n*/") [];
    (* tsql_refusal's text for a GO repeat *)
    Run.eq (S.tsql_refusal "select 1\nGO 5\n") (Some "`GO` is a client batch separator, not T-SQL: one query is one batch"))
