(* the effect shape of a T-SQL text, a walk of its parse (no solver): the snapshot columns
   it reads, per table, and its writes, per table, operation and columns; an update or delete with no where and no
   restricting join (an unbounded write); an exec of a contracted procedure reads and writes what its contract
   declares, any other exec and any unparsed or merge statement may write any table ("*"). A local relation (@t, #t)
   and a CTE are no table. *)

module P = Sql_parse
module Sc = Sql_schema

let lc = String.lowercase_ascii

type write = { wtable : string; op : string; wcols : string list }

(* unknown: a written table the schema snapshot lacks (a non-empty snapshot only) *)
type t = { reads : (string * string list) list; writes : write list; unbounded : (string * string * P.span) list; unknown : string list }

let strip_dbo n =
  let n = lc n in
  if String.length n > 4 && String.sub n 0 4 = "dbo." then String.sub n 4 (String.length n - 4) else n

let is_local n = String.length n > 0 && (n.[0] = '@' || n.[0] = '#')

type acc = { mutable r : (string * string) list; mutable w : write list; mutable unb : (string * string * P.span) list; mutable unk : string list }

(* a scope: (alias, table option) per source of one block; [outer] the enclosing blocks' *)
let walk ~(schema : Sc.t) ~(contract : string -> (string list * string list) option) (sts : P.st list) =
  let a = { r = []; w = []; unb = []; unk = [] } in
  let cols_of t = match Sc.find_table schema t with Some tb -> List.map (fun (c : Sc.column) -> lc c.cname) tb.columns | None -> [] in
  let read t c = if not (List.mem (t, c) a.r) then a.r <- (t, c) :: a.r in
  (* a table outside a non-empty snapshot is unknown, and its write is of every column *)
  let write wtable op wcols =
    let known = wtable = "*" || schema.tables = [] || Sc.find_table schema wtable <> None in
    if not known && not (List.mem wtable a.unk) then a.unk <- wtable :: a.unk;
    a.w <- { wtable; op; wcols = List.sort_uniq compare (if known then wcols else "*" :: wcols) } :: a.w
  in
  (* every column of [t] when the snapshot has it, else "*" (a columnless insert, an output into with no list) *)
  let all_cols t = match cols_of t with [] -> [ "*" ] | l -> l in
  let rec ex ctes scopes (e : P.e) =
    let go = ex ctes scopes in
    match e.e with
    | P.Col (Some al, c) -> (
        let al = lc al and c = lc c in
        match List.find_map (fun sc -> List.assoc_opt al sc) scopes with Some (Some t) -> read t c | _ -> ())
    | P.Col (None, c) -> (
        let c = lc c in
        (* the innermost block with a source having the column; every such source of it (the checker refuses an
           ambiguous one) *)
        let has (_, t) = match t with Some t -> List.mem c (cols_of t) | None -> false in
        match List.find_opt (List.exists has) scopes with
        | Some sc -> List.iter (fun (_, t) -> match t with Some t when List.mem c (cols_of t) -> read t c | _ -> ()) sc
        | None -> (
            (* no snapshot (a val under no policy): the one source of the innermost block *)
            match scopes with [ (_, Some t) ] :: _ when cols_of t = [] -> read t c | _ -> ()))
    | P.Star al -> (
        match scopes with
        | sc :: _ ->
            List.iter
              (fun (x, t) -> match t with Some t when al = None || Some x = Option.map lc al -> List.iter (read t) (cols_of t) | _ -> ())
              sc
        | [] -> ())
    | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null -> ()
    | P.Bin (_, x, y) | P.And (x, y) | P.Or (x, y) | P.Like (x, y, _) -> go x; go y
    | P.Not x | P.Is_null (x, _) | P.Cast (x, _) -> go x
    | P.In (x, l, _) -> go x; List.iter go l
    | P.In_q (x, q, _) -> go x; query ctes scopes q
    | P.Exists q | P.Sub q -> query ctes scopes q
    | P.Between (x, y, z) -> go x; go y; go z
    | P.Call (_, l) -> List.iter go l
    | P.Case (x, arms, d) -> Option.iter go x; List.iter (fun (c, v) -> go c; go v) arms; Option.iter go d
  and src_scope ctes scopes (s : P.src) =
    match s with
    | P.Tbl (n, al) ->
        let t = strip_dbo n in
        let name = match al with Some x -> lc x | None -> (match String.rindex_opt t '.' with Some i -> String.sub t (i + 1) (String.length t - i - 1) | None -> t) in
        (name, if is_local t || List.mem t ctes then None else Some t)
    | P.Derived (q, al) -> query ctes scopes q; (lc al, None)
    | P.Apply (_, args, al, _) -> List.iter (ex ctes scopes) args; (Option.fold ~none:"" ~some:lc al, None)
  and from_scope ctes scopes = function
    | None -> []
    | Some (s, joins) -> src_scope ctes scopes s :: List.map (fun (j : P.join) -> src_scope ctes scopes j.src) joins
  and from_on ctes scopes = function
    | None -> ()
    | Some (_, joins) -> List.iter (fun (j : P.join) -> Option.iter (ex ctes scopes) j.on) joins
  and query ctes scopes (q : P.q) =
    let ctes = List.fold_left (fun ctes (n, _, b) -> query ctes scopes b; lc n :: ctes) ctes q.ctes in
    let sc = from_scope ctes scopes q.from in
    let scopes = sc :: scopes in
    from_on ctes scopes q.from;
    List.iter (function P.Assign (_, e) | P.Expr (e, _) -> ex ctes scopes e) q.items;
    List.iter (ex ctes scopes) (Option.to_list q.top @ Option.to_list q.where @ q.group @ Option.to_list q.having @ q.order);
    Option.iter (fun (_, q') -> query ctes (List.tl scopes) q') q.setop
  in
  (* the target of an update/delete: an alias of its from, else the named table *)
  let target sc t = let t' = lc t in match List.assoc_opt t' sc with Some (Some x) -> x | _ -> strip_dbo t in
  (* a syntactic backstop, no proof. The conditions are the where and the on of every inner join. A
     column resolves to a source of the statement: a qualifier through the from's names (an alias hides
     its table's name), an unqualified column to every source having it; anything else resolves to no
     source and never bounds. A source is bounded when a condition has a conjunct that mentions a column
     of it, is no comparison of an expression with itself, and whose every other column is of a source
     already bounded (parameters, literals, locals and subqueries are fine); an or bounds a source only
     when every disjunct does. The least fixed point: a cycle of ties bounds nothing. A write is bounded
     when its target row's source is. A mention is direct (not inside a subquery, except the left operand
     of an in). *)
  let rec erase (e : P.e) : P.e =
    let n =
      match e.e with
      | P.Col (q, c) -> P.Col (Option.map lc q, lc c)
      | P.Bin (o, x, y) -> P.Bin (o, erase x, erase y)
      | P.Not x -> P.Not (erase x)
      | P.Cast (x, t) -> P.Cast (erase x, lc t)
      | P.Call (f, l) -> P.Call (lc f, List.map erase l)
      | P.Prm p -> P.Prm (lc p)
      | (P.Sysv _ | P.Lit _ | P.Null | P.Star _) as n -> n
      | _ -> raise Exit
    in
    { e = n; espan = (0, 0) }
  in
  let same x y = try erase x = erase y with Exit -> false in
  (* the sources a condition's columns resolve to; "" stands for a column resolving to no source *)
  let refs sc (e : P.e) =
    (* an exact name first, else the one source whose exposed name (the last part) is the qualifier's *)
    let exposed n = match String.rindex_opt n '.' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n in
    let one q =
      if List.mem_assoc q sc then q
      else match List.filter (fun (x, _) -> exposed x = exposed q) sc with [ (x, _) ] -> x | _ -> ""
    in
    let rec go (e : P.e) =
      match e.e with
      | P.Col (Some q, _) -> [ one (lc q) ]
      | P.Col (None, c) -> (
          let c = lc c in
          match List.filter_map (fun (x, t) -> match t with Some t when List.mem c (cols_of t) -> Some x | _ -> None) sc with [] -> [ "" ] | l -> l)
      | P.Bin (_, x, y) | P.And (x, y) | P.Or (x, y) | P.Like (x, y, _) -> go x @ go y
      | P.Not x | P.Is_null (x, _) | P.Cast (x, _) | P.In_q (x, _, _) -> go x
      | P.In (x, l, _) -> List.concat_map go (x :: l)
      | P.Between (x, y, z) -> List.concat_map go [ x; y; z ]
      | P.Call (_, l) -> List.concat_map go l
      | P.Case (x, arms, d) -> List.concat_map go (Option.to_list x @ List.concat_map (fun (c, v) -> [ c; v ]) arms @ Option.to_list d)
      | _ -> []
    in
    go e
  in
  let rec self (e : P.e) = match e.e with P.Bin (_, x, y) -> same x y | P.Not x -> self x | _ -> false in
  (* does [e] bound source [x], given the bounded sources [b] *)
  let rec bounds sc b x (e : P.e) =
    match e.e with
    | P.And (l, r) -> bounds sc b x l || bounds sc b x r
    | P.Or (l, r) -> bounds sc b x l && bounds sc b x r
    | _ ->
        let rs = refs sc e in
        List.mem x rs && (not (self e)) && List.for_all (fun r -> r = x || (r <> "" && List.mem r b)) rs
  in
  let restricted sc talias from where =
    let conds = Option.to_list where @ (match from with Some (_, joins) -> List.filter_map (fun (j : P.join) -> if j.kind = "inner" then j.on else None) joins | None -> []) in
    let names = List.sort_uniq compare (talias :: List.map fst sc) in
    let rec fix b =
      match List.filter (fun x -> (not (List.mem x b)) && List.exists (bounds sc b x) conds) names with [] -> b | l -> fix (l @ b)
    in
    List.mem talias (fix [])
  in
  (* the alias the target row goes by in its statement *)
  let talias_of sc t tt = let t' = lc t in if List.mem_assoc t' sc then t' else (match String.rindex_opt tt '.' with Some i -> String.sub tt (i + 1) (String.length tt - i - 1) | None -> tt) in
  (* the output clause: its columns are read (inserted./deleted. name the target row), its into is an
     insert of the listed columns, every column with no list *)
  let output tt sc (o : P.output option) =
    Option.iter
      (fun (o : P.output) ->
        let sc = ("inserted", Some tt) :: ("deleted", Some tt) :: sc in
        List.iter (ex [] [ sc ]) o.cols;
        match o.into with
        | Some t when not (is_local (strip_dbo t)) -> write (strip_dbo t) "insert" (match o.into_cols with Some l -> List.map lc l | None -> all_cols (strip_dbo t))
        | _ -> ())
      o
  in
  let col c = lc (match String.rindex_opt c '.' with Some i -> String.sub c (i + 1) (String.length c - i - 1) | None -> c) in
  let rec st (s : P.st) =
    match s.st with
    | P.Declare l -> List.iter (fun (_, _, e) -> Option.iter (ex [] []) e) l
    | P.Declare_table _ | P.Set_option _ | P.Tx _ -> ()
    | P.Set (_, e) -> ex [] [] e
    | P.Select q -> query [] [] q
    | P.Insert (t, cols, src, out) ->
        let t = strip_dbo t in
        (match src with `Values rows -> List.iter (List.iter (ex [] [])) rows | `Query q -> query [] [] q);
        output t [] out;
        if not (is_local t) then write t "insert" (match cols with Some l -> List.map col l | None -> all_cols t)
    | P.Update (t, sets, from, where, out) ->
        let sc = from_scope [] [] from in
        let tt = target sc t in
        let sc = if sc = [] then [ (lc t, if is_local tt then None else Some tt) ] else sc in
        from_on [] [ sc ] from;
        List.iter (fun (_, e) -> ex [] [ sc ] e) sets;
        Option.iter (ex [] [ sc ]) where;
        output tt sc out;
        if not (is_local tt) then (
          write tt "update" (List.filter_map (fun (c, _) -> if c <> "" && c.[0] = '@' then None else Some (col c)) sets);
          if not (restricted sc (talias_of sc t tt) from where) then a.unb <- (tt, "update", s.sspan) :: a.unb)
    | P.Delete (t, from, where, out) ->
        let sc = from_scope [] [] from in
        let tt = target sc t in
        let sc = if sc = [] then [ (lc t, if is_local tt then None else Some tt) ] else sc in
        from_on [] [ sc ] from;
        Option.iter (ex [] [ sc ]) where;
        output tt sc out;
        if not (is_local tt) then (
          write tt "delete" [ "*" ];
          if not (restricted sc (talias_of sc t tt) from where) then a.unb <- (tt, "delete", s.sspan) :: a.unb)
    | P.If (c, x, y) -> ex [] [] c; st x; Option.iter st y
    | P.Block l -> List.iter st l
    | P.Proc (_, _, b) -> st b
    | P.Try (x, y) -> List.iter st x; List.iter st y
    | P.Return e -> Option.iter (ex [] []) e
    | P.Throw l -> List.iter (ex [] []) l
    | P.Exec (_, name, args) -> (
        List.iter (fun (_, e, _) -> ex [] [] e) args;
        match contract name with
        | Some (rs, ws) -> List.iter (fun t -> read t "*") rs; List.iter (fun t -> write t ("exec " ^ strip_dbo name) [ "*" ]) ws
        | None -> write "*" ("exec " ^ strip_dbo name) [ "*" ])
    | P.Merge (t, _, _, _) -> write (strip_dbo t) "merge" [ "*" ]; write "*" "merge" [ "*" ]
    | P.Unparsed { head; _ } -> write "*" ("unparsed " ^ lc head) [ "*" ]
  in
  List.iter st sts;
  let tables = List.sort_uniq compare (List.map fst a.r) in
  { reads = List.map (fun t -> (t, List.sort_uniq compare (List.filter_map (fun (t', c) -> if t' = t then Some c else None) a.r))) tables;
    writes =
      (* one line per table and operation, the columns of its statements merged *)
      List.map
        (fun (wtable, op) -> { wtable; op; wcols = List.sort_uniq compare (List.concat_map (fun w -> if w.wtable = wtable && w.op = op then w.wcols else []) a.w) })
        (List.sort_uniq compare (List.map (fun w -> (w.wtable, w.op)) a.w));
    unbounded = List.rev a.unb;
    unknown = List.sort_uniq compare a.unk }

let empty = { reads = []; writes = []; unbounded = []; unknown = [] }
let no_schema : Sc.t = { dialect = "mssql"; tables = [] }

let of_text ?(contract = fun _ -> None) ~schema src = walk ~schema ~contract (P.parse P.Mssql src)

(* the effects of several texts as one (the literals of one item): reads and writes merged per table
   and per table and operation *)
let merge (l : t list) =
  let reads = List.concat_map (fun e -> e.reads) l and ws = List.concat_map (fun e -> e.writes) l in
  let tables = List.sort_uniq compare (List.map fst reads) in
  { reads = List.map (fun t -> (t, List.sort_uniq compare (List.concat_map (fun (t', cs) -> if t' = t then cs else []) reads))) tables;
    writes =
      List.map
        (fun (wtable, op) -> { wtable; op; wcols = List.sort_uniq compare (List.concat_map (fun w -> if w.wtable = wtable && w.op = op then w.wcols else []) ws) })
        (List.sort_uniq compare (List.map (fun w -> (w.wtable, w.op)) ws));
    unbounded = List.concat_map (fun e -> e.unbounded) l;
    unknown = List.sort_uniq compare (List.concat_map (fun e -> e.unknown) l) }

(* "notebooks.title" per read column; "notebooks update title modified" per write *)
let read_lines t = List.concat_map (fun (tb, cs) -> List.map (fun c -> tb ^ "." ^ c) cs) t.reads
let write_lines t = List.map (fun w -> String.concat " " (w.wtable :: w.op :: w.wcols)) t.writes
