(* The fine-grained forms of a parsed T-SQL batch. A form is a constructor in its position and shape: an
   aggregate by name, query position and clause; a scalar function by name; a cast by target type; a
   system variable by name; each operator; each statement shape. Sql_policy accepts a batch only if every
   form it holds has a modelled row of its form table; any other form, an unknown function name included,
   refuses the batch. The walk that assigns forms names each constructor of a Sql_parse expression,
   source, item or statement, so a new constructor does not compile until it has a form here. A wildcard
   over one of them appears only where it maps every other constructor to one form (q:top-expr) or adds
   no form (beside e:count-local, in the convert-type arm of a call, and in the count-local helpers,
   which select statements). *)
module P = Sql_parse

let lc = String.lowercase_ascii

let aggregates =
  [ "count"; "count_big"; "sum"; "min"; "max"; "avg"; "string_agg"; "stdev"; "stdevp"; "var"; "varp"; "checksum_agg"; "grouping";
    "grouping_id"; "approx_count_distinct" ]

let cmp6 = [ "="; "<>"; "<"; ">"; "<="; ">=" ]
let cmp_all = [ "="; "<>"; "!="; "<"; ">"; "<="; ">="; "!<"; "!>" ]

(* a type's base name: `nvarchar(50)` is `nvarchar` *)
let base ty = lc (String.trim (List.hd (String.split_on_char '(' ty)))

let is_col (x : P.e) =
  match x.e with
  | P.Col _ -> true
  | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _ | P.Like _
  | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ -> false

let is_int (x : P.e) =
  match x.e with
  | P.Lit (P.LNum _) -> true
  | P.Lit (P.LStr _) | P.Col _ | P.Prm _ | P.Sysv _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _
  | P.Exists _ | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ -> false

let last_seg n = match String.rindex_opt n '.' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n

(* the forms an if condition may hold, none of which raises a run-time error: names, parameters,
   integer and string literals, NULL, Kleene connectives, a comparison (Sql_policy refuses one of two types in an if
   condition: a conversion may fail), [not] exists over table rows with inner joins, an exists's select list,
   isnull of one type (Sql_policy refuses a converting isnull there) *)
let if_safe =
  [ "e:col"; "e:prm"; "e:int"; "e:str"; "e:null"; "e:and"; "e:or"; "e:not"; "e:cmp"; "e:is-null"; "e:is-not-null"; "e:exists"; "e:not-exists";
    "src:table"; "join:inner"; "item:expr@exists"; "fn:isnull" ]

(* the accepted throw: a literal error number >= 50000, a string literal, a literal state 0..255 *)
let throw_ok (l : P.e list) =
  let int (x : P.e) =
    match x.e with
    | P.Lit (P.LNum n) when n <> "" && String.for_all (fun c -> c >= '0' && c <= '9') n && String.length n <= 9 -> Some (int_of_string n)
    | P.Lit _ | P.Col _ | P.Prm _ | P.Sysv _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _
    | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ -> None
  in
  match l with
  | [ num; { e = P.Lit (P.LStr _); _ }; state ] -> (
      match int num, int state with Some n, Some s -> n >= 50000 && s >= 0 && s <= 255 | _ -> false)
  | _ -> false

(* the aggregates an expression calls, a subquery's not looked into *)
let rec aggs_in (x : P.e) =
  match x.e with
  | P.Call (f, args) -> (if List.mem (lc f) aggregates then [ lc f ] else []) @ List.concat_map aggs_in args
  | P.Bin (_, a, b) | P.And (a, b) | P.Or (a, b) | P.Like (a, b, _) -> aggs_in a @ aggs_in b
  | P.Not a | P.Is_null (a, _) | P.Cast (a, _) | P.In_q (a, _, _) -> aggs_in a
  | P.Between (a, b, c) -> aggs_in a @ aggs_in b @ aggs_in c
  | P.In (a, l, _) -> List.concat_map aggs_in (a :: l)
  | P.Case (s, arms, el) -> List.concat_map aggs_in (Option.to_list s @ List.concat_map (fun (a, b) -> [ a; b ]) arms @ Option.to_list el)
  | P.Col _ | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Star _ | P.Sub _ | P.Exists _ -> []

(* a column outside every aggregate, a subquery's not looked into; beside an aggregate
   with no group by it is SQL Server's error 8120 *)
let rec bare (x : P.e) =
  match x.e with
  | P.Col _ -> true
  | P.Call (f, args) -> (not (List.mem (lc f) aggregates)) && List.exists bare args
  | P.Bin (_, a, b) | P.And (a, b) | P.Or (a, b) | P.Like (a, b, _) -> bare a || bare b
  | P.Not a | P.Is_null (a, _) | P.Cast (a, _) | P.In_q (a, _, _) -> bare a
  | P.Between (a, b, c) -> bare a || bare b || bare c
  | P.In (a, l, _) -> List.exists bare (a :: l)
  | P.Case (s, arms, el) -> List.exists bare (Option.to_list s @ List.concat_map (fun (a, b) -> [ a; b ]) arms @ Option.to_list el)
  | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Star _ | P.Sub _ | P.Exists _ -> false

let call_of (x : P.e) =
  match x.e with
  | P.Call (f, args) -> Some (lc f, args)
  | P.Col _ | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _
  | P.Like _ | P.Between _ | P.Case _ | P.Cast _ | P.Sub _ -> None

(* the query's position: stmt (a statement select), assign (a select-assign), insert (an insert's select), exists,
   in, sub (a scalar subquery), derived, cte, set (set @v = (select ..)), setop; the clause: items, where, on, group,
   having, order, top *)
type cx = { pos : string; clause : string; own : string list; xml : string list; ctes : string list; in_if : bool }

(* the count locals of a batch. [set @l = @@rowcount] is the form st:set-rowcount only when the
   statement right before it in the same statement list is an insert, update or delete with no output clause, and
   @l is declared int with no initialiser or the literal 0; any other @@rowcount is st:set-rowcount-misplaced or,
   outside a set, sysv:rowcount (both refused). A count local is any local a [set .. = @@rowcount] assigns; it may
   appear only as an aliased item of a statement-level select with no from whose every item is a count local
   (st:select-counts), and that select is the one last statement of the statement list holding the count sets
   (else st:select-counts-misplaced, refused); any other use or assignment of it is e:count-local
   (refused), at set, select-assign, declare, exec @c =, update .. set @c = and an output argument alike. Names
   compare lowercased, and the int declaration is looked up anywhere in the batch: a local is batch-scoped, so one
   in another block is the same local, and one declared after the set is a server error (137, "Must declare the
   scalar variable"), never another count. Sql_policy models its value as any system value's: a fresh integer *)
let count_name n = let n = lc n in if String.length n > 0 && n.[0] = '@' then String.sub n 1 (String.length n - 1) else n

let is_rowcount (y : P.e) =
  match y.e with
  | P.Sysv s -> lc s = "rowcount"
  | P.Col _ | P.Prm _ | P.Lit _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _ | P.Like _
  | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
      false

let is_zero (y : P.e) =
  match y.e with
  | P.Lit (P.LNum "0") -> true
  | P.Lit _ | P.Col _ | P.Prm _ | P.Sysv _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _
  | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
      false

(* (the count locals, the spans of the well-placed sets, the int locals declared with no initialiser or 0) *)
let count_scan (sts : P.st list) =
  let locals = ref [] and good = ref [] and ints = ref [] in
  let dml (prev : P.st option) =
    match prev with
    | Some { st = P.Insert (_, _, _, None) | P.Update (_, _, _, _, None) | P.Delete (_, _, _, None); _ } -> true
    | Some
        { st =
            ( P.Insert _ | P.Update _ | P.Delete _ | P.Declare _ | P.Declare_table _ | P.Set _ | P.Set_option _ | P.Select _ | P.Merge _ | P.If _ | P.Block _
            | P.Try _ | P.Tx _ | P.Return _ | P.Throw _ | P.Exec _ | P.Proc _ | P.Unparsed _ );
          _ }
    | None ->
        false
  in
  let rec block (l : P.st list) =
    ignore
      (List.fold_left
         (fun prev (s : P.st) ->
           (match s.st with
            | P.Set (n, y) when is_rowcount y ->
                locals := count_name n :: !locals;
                if dml prev then good := s.sspan :: !good
            | P.Declare l ->
                List.iter (fun (n, ty, init) -> if base ty = "int" && (match init with None -> true | Some y -> is_zero y) then ints := count_name n :: !ints) l
            | P.Block l -> block l
            | P.If (_, t, e) -> block [ t ]; Option.iter (fun e -> block [ e ]) e
            | P.Proc (_, _, b) -> block [ b ]
            | P.Try (a, b) -> block a; block b
            | P.Set _ | P.Declare_table _ | P.Set_option _ | P.Select _ | P.Insert _ | P.Update _ | P.Delete _ | P.Merge _ | P.Return _ | P.Throw _ | P.Exec _
            | P.Tx _ | P.Unparsed _ ->
                ());
           Some s)
         None l)
  in
  block sts;
  (!locals, !good, !ints)

let forms (sts : P.st list) : (string * P.span) list =
  let acc = ref [] in
  let add sp f = acc := (f, sp) :: !acc in
  let counts, good_sets, int_locals = count_scan sts in
  let is_count n = List.mem (count_name n) counts in
  let count_select (q : P.q) =
    q.from = None && q.items <> [] && q.ctes = [] && (not q.distinct) && q.top = None && q.where = None && q.group = [] && q.having = None
    && q.order = [] && q.setop = None && (not q.for_json) && q.marks = []
    && List.for_all
         (function
           | P.Expr ({ e = P.Prm n; _ }, Some _) -> is_count n
           | P.Expr _ | P.Assign _ -> false)
         q.items
  in
  (* the count locals in the order the batch declares them (first declaration, any
     block), and the count sets after a local's first: a count local is set once *)
  let declared =
    let acc = ref [] in
    let rec walk (l : P.st list) =
      List.iter
        (fun (s : P.st) ->
          match s.st with
          | P.Declare l -> List.iter (fun (n, _, _) -> let n = count_name n in if not (List.mem n !acc) then acc := !acc @ [ n ]) l
          | P.Block l -> walk l
          | P.If (_, t, e) -> walk [ t ]; Option.iter (fun e -> walk [ e ]) e
          | P.Proc (_, _, b) -> walk [ b ]
          | P.Try (a, b) -> walk a; walk b
          | P.Set _ | P.Declare_table _ | P.Set_option _ | P.Select _ | P.Insert _ | P.Update _ | P.Delete _ | P.Merge _ | P.Return _ | P.Throw _
          | P.Exec _ | P.Tx _ | P.Unparsed _ ->
              ())
        l
    in
    walk sts;
    !acc
  in
  let reset_sets =
    let seen = ref [] and again = ref [] in
    let rec walk (l : P.st list) =
      List.iter
        (fun (s : P.st) ->
          match s.st with
          | P.Set (n, y) when is_rowcount y -> let n = count_name n in if List.mem n !seen then again := s.sspan :: !again else seen := n :: !seen
          | P.Block l -> walk l
          | P.If (_, t, e) -> walk [ t ]; Option.iter (fun e -> walk [ e ]) e
          | P.Proc (_, _, b) -> walk [ b ]
          | P.Try (a, b) -> walk a; walk b
          | P.Set _ | P.Declare _ | P.Declare_table _ | P.Set_option _ | P.Select _ | P.Insert _ | P.Update _ | P.Delete _ | P.Merge _ | P.Return _
          | P.Throw _ | P.Exec _ | P.Tx _ | P.Unparsed _ ->
              ())
        l
    in
    walk sts;
    !again
  in
  (* the count select of a list lists each count local the list sets exactly once, in declaration order, the
     i-th under the alias c<i> (case-blind), so the row is the list's counts, each once *)
  let lists_counts (sets : P.st list) (q : P.q) =
    let locals = List.sort_uniq compare (List.filter_map (fun (s : P.st) -> match s.st with P.Set (n, _) -> Some (count_name n) | _ -> None) sets) in
    let index n = let rec go i = function [] -> None | x :: r -> if x = n then Some i else go (i + 1) r in go 0 declared in
    if List.exists (fun n -> index n = None) locals then false
    else
      let ordered = List.sort (fun a b -> compare (index a) (index b)) locals in
      List.length ordered = List.length q.items
      && List.for_all2
           (fun (i, n) it -> match it with P.Expr ({ e = P.Prm p; _ }, Some a) -> count_name p = n && lc a = "c" ^ string_of_int (i + 1) | P.Expr _ | P.Assign _ -> false)
           (List.mapi (fun i n -> (i, n)) ordered) q.items
  in
  (* a statement list holding a count set has exactly one count select, its last statement; every
     other count select, and the last count set of a list with none, is st:select-counts-misplaced (refused) *)
  let good_selects, orphan_sets =
    let good = ref [] and orphan = ref [] in
    let rec block (l : P.st list) =
      let sets = List.filter (fun (s : P.st) -> match s.st with P.Set (_, y) -> is_rowcount y | _ -> false) l in
      let sels = List.filter (fun (s : P.st) -> match s.st with P.Select q -> count_select q | _ -> false) l in
      (match (sets, sels, List.rev l) with
       | [], _, _ -> ()
       | _, [ ({ st = P.Select q; _ } as s) ], last :: _ when s.sspan = last.sspan && lists_counts sets q -> good := s.sspan :: !good
       | _, [], _ -> orphan := (List.hd (List.rev sets)).sspan :: !orphan
       | _, _, _ -> ());
      List.iter
        (fun (s : P.st) ->
          match s.st with
          | P.Block l -> block l
          | P.If (_, t, e) -> block [ t ]; Option.iter (fun e -> block [ e ]) e
          | P.Proc (_, _, b) -> block [ b ]
          | P.Try (a, b) -> block a; block b
          | P.Set _ | P.Declare _ | P.Declare_table _ | P.Set_option _ | P.Select _ | P.Insert _ | P.Update _ | P.Delete _ | P.Merge _ | P.Return _
          | P.Throw _ | P.Exec _ | P.Tx _ | P.Unparsed _ ->
              ())
        l
    in
    block sts;
    (!good, !orphan)
  in
  (* inside an if condition (its subqueries included) a form that may raise a run-time error is also
     `if:<form>`, refused: under XACT_ABORT OFF a statement-terminating error in the condition runs neither branch
     and the batch goes on, which the encoding of the branches does not model *)
  let note cx sp f = add sp f; if cx.in_if && not (List.mem f if_safe) then add sp ("if:" ^ f) in
  let rec value cx (x : P.e) =
    let a = note cx x.espan in
    match x.e with
    | P.Col _ -> a "e:col"
    | P.Prm n -> a "e:prm"; if is_count n then a "e:count-local"
    | P.Sysv s -> a ("sysv:" ^ lc s)
    | P.Lit (P.LNum n) -> a (if String.for_all (fun c -> c >= '0' && c <= '9') n then "e:int" else "e:decimal")
    | P.Lit (P.LStr _) -> a "e:str"
    | P.Null -> a "e:null"
    | P.Star None -> a "e:star"
    | P.Star (Some _) -> a "e:qstar"
    | P.Bin (o, l, r) when List.mem o cmp_all -> a "e:pred-value"; cond cx { x with e = P.Bin (o, l, r) }
    | P.Bin ("-", { e = P.Lit (P.LNum "0"); espan = i, j }, r) when i = j -> a "op:neg"; value cx r
    | P.Bin (o, l, r) ->
        let str (y : P.e) =
          match y.e with
          | P.Lit (P.LStr _) -> true
          | P.Lit (P.LNum _) | P.Col _ | P.Prm _ | P.Sysv _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _
          | P.Exists _ | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ -> false
        in
        a (if o = "+" && (str l || str r) then "op:concat" else "op:" ^ o);
        value cx l; value cx r
    | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _ | P.Like _ | P.Between _ -> a "e:pred-value"; cond cx x
    | P.Call (f, args) -> call cx x f args
    | P.Case (subj, arms, els) ->
        a (if subj = None then "e:case-searched" else "e:case-simple");
        if els = None then a "e:case-noelse";
        Option.iter (value cx) subj;
        List.iter (fun (w, t) -> (if subj = None then cond cx w else value cx w); value cx t) arms;
        Option.iter (value cx) els
    | P.Cast (y, ty) -> a ("cast:" ^ base ty); value cx y
    | P.Sub q -> a "e:sub"; query { cx with pos = "sub" } q
  and cond cx (x : P.e) =
    let a = note cx x.espan in
    match x.e with
    | P.And (l, r) -> a "e:and"; cond cx l; cond cx r
    | P.Or (l, r) -> a "e:or"; cond cx l; cond cx r
    | P.Not { e = P.Exists q; _ } -> a "e:not-exists"; query { cx with pos = "exists" } q
    | P.Not y -> a "e:not"; cond cx y
    | P.Bin (o, l, r) when List.mem o cmp_all -> a (if List.mem o cmp6 then "e:cmp" else "op:" ^ o); value cx l; value cx r
    | P.Is_null (y, isnull) -> a (if isnull then "e:is-null" else "e:is-not-null"); value cx y
    | P.In (y, l, n) -> a (if n then "e:not-in-list" else "e:in-list"); value cx y; List.iter (value cx) l
    | P.In_q (y, q, n) -> a (if n then "e:not-in-sub" else "e:in-sub"); value cx y; query { cx with pos = "in" } q
    | P.Exists q -> a "e:exists"; query { cx with pos = "exists" } q
    | P.Like (l, r, n) -> a (if n then "e:not-like" else "e:like"); value cx l; value cx r
    | P.Between (y, lo, hi) -> a "e:between"; value cx y; value cx lo; value cx hi
    | P.Col _ | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Star _ | P.Bin _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ -> a "e:value-cond"; value cx x
  and call cx (x : P.e) f args =
    let a = note cx x.espan in
    let f = lc f in
    if List.mem f aggregates then (
      a (Printf.sprintf "agg:%s@%s.%s" f cx.pos cx.clause);
      List.iter
        (fun (y : P.e) ->
          match y.e with
          | P.Star None -> a "agg-arg:star"
          | P.Lit (P.LNum _) -> a "agg-arg:int"
          | P.Col (Some q, _) when List.mem (lc q) cx.own -> a "agg-arg:col-own"
          | P.Col (Some _, _) -> a "agg-arg:col-outer"
          | P.Col (None, _) -> a "agg-arg:col-unqualified"
          | P.Prm _ | P.Sysv _ | P.Lit (P.LStr _) | P.Null | P.Star (Some _) | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _
          | P.Exists _ | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
              a "agg-arg:expr"; value { cx with clause = "agg" } y)
        args)
    else
      match String.rindex_opt f '.' with
      | Some i ->
          let recv = String.sub f 0 i and m = String.sub f (i + 1) (String.length f - i - 1) in
          a (if List.mem recv cx.xml then "xml:" ^ m else "fn:user");
          List.iter (value cx) args
      | None -> (
          a ("fn:" ^ f);
          match f, args with
          | ("convert" | "try_convert"), { e = P.Col (None, ty); espan } :: rest -> note cx espan ("convert:" ^ base ty); List.iter (value cx) rest
          | _ -> List.iter (value cx) args)
  and query cx (q : P.q) =
    let a = note cx q.qspan in
    let p = cx.pos in
    if q.ctes <> [] then a "q:cte";
    List.iter (fun (_, cols, b) -> if cols <> [] then a "q:cte-cols"; query { cx with pos = "cte"; clause = "items" } b) q.ctes;
    let cx = { cx with ctes = List.map (fun (n, _, _) -> lc n) q.ctes @ cx.ctes; own = [] } in
    if q.distinct then a ("q:distinct@" ^ p);
    List.iter (fun m -> a ("mark:" ^ m)) q.marks;
    (match q.setop with Some (o, r) -> a ("q:" ^ o); query { cx with pos = "setop" } r | None -> ());
    if q.for_json then a ("q:for-json@" ^ p);
    let cx = match q.from with Some f -> from cx q.qspan f | None -> a ("q:no-from@" ^ p); cx in
    Option.iter
      (fun (t : P.e) ->
        a ("q:top@" ^ p);
        (* a lone @name (a placeholder or a local) is q:top-param, any other expression that is
           not an integer literal q:top-expr; the value is walked either way *)
        if not (is_int t) then (
          (match t.e with P.Prm _ -> a "q:top-param" | _ -> a "q:top-expr");
          value { cx with clause = "top" } t))
      q.top;
    let assigns = List.filter (function P.Assign _ -> true | P.Expr _ -> false) q.items in
    if List.length assigns > 1 then a "q:multi-assign";
    List.iter
      (function
        | P.Expr ({ e = P.Star None; _ }, _) -> a "item:star"
        | P.Expr ({ e = P.Star (Some _); _ }, _) -> a "item:qstar"
        | P.Expr (y, _) -> a ("item:expr@" ^ p); value { cx with clause = "items" } y
        | P.Assign (_, y) ->
            let shape =
              match y.e with
              | P.Col _ -> "col" | P.Prm _ -> "prm" | P.Lit (P.LNum _) -> "int" | P.Lit (P.LStr _) -> "str" | P.Null -> "null"
              | P.Sysv _ | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _ | P.Exists _ | P.Like _ | P.Between _
              | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ -> "expr"
            in
            a ("item:assign-" ^ shape);
            value { cx with clause = "items" } y)
      q.items;
    if p = "stmt" then agg_shape cx q;
    Option.iter (cond { cx with clause = "where" }) q.where;
    if q.group <> [] then
      a (if List.for_all is_col q.group then "q:group@" ^ p else "q:group-expr");
    List.iter (value { cx with clause = "group" }) q.group;
    Option.iter (fun h -> a ("q:having@" ^ p); cond { cx with clause = "having" } h) q.having;
    if q.order <> [] then a ("q:order@" ^ p);
    List.iter (value { cx with clause = "order" }) q.order
  (* a statement select's aggregate shape. q:agg-mix@stmt (refused): an aggregate beside a column
     outside every aggregate, no group by (error 8120). q:agg-shape@stmt (refused): count or min as the select
     list other than every item one aggregate call, count's argument `*`, min's one column of the query's own
     sources, with no group by, having, order by, distinct or top *)
  and agg_shape cx (q : P.q) =
    let es = List.filter_map (function P.Expr (y, _) -> Some y | P.Assign _ -> None) q.items in
    let aggs = List.concat_map aggs_in es in
    if aggs <> [] && q.group = [] && List.exists bare es then note cx q.qspan "q:agg-mix@stmt";
    if List.exists (fun f -> f = "count" || f = "min") aggs then (
      let own (y : P.e) =
        match y.e with
        | P.Col (Some t, _) -> List.mem (lc t) cx.own
        | P.Col (None, _) | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Star _ | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _
        | P.Exists _ | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
            false
      in
      let star (y : P.e) =
        match y.e with
        | P.Star None -> true
        | P.Star (Some _) | P.Col _ | P.Prm _ | P.Sysv _ | P.Lit _ | P.Null | P.Bin _ | P.Not _ | P.And _ | P.Or _ | P.Is_null _ | P.In _ | P.In_q _
        | P.Exists _ | P.Like _ | P.Between _ | P.Call _ | P.Case _ | P.Cast _ | P.Sub _ ->
            false
      in
      let item = function
        | P.Expr (y, _) -> (
            match call_of y with
            | Some ("count", [ a ]) -> star a
            | Some ("min", [ a ]) -> own a
            | Some (f, _) -> List.mem f aggregates && f <> "count" && f <> "min"
            | None -> false)
        | P.Assign _ -> false
      in
      if not (List.for_all item q.items && q.group = [] && q.having = None && q.order = [] && (not q.distinct) && q.top = None) then
        note cx q.qspan "q:agg-shape@stmt")
  and from cx sp (s, joins) =
    let cx = source cx sp s in
    List.fold_left
      (fun cx (j : P.join) ->
        note cx sp ("join:" ^ j.kind);
        let cx = source cx sp j.src in
        Option.iter (cond { cx with clause = "on" }) j.on;
        cx)
      cx joins
  and source cx sp (s : P.src) =
    match s with
    | P.Tbl (n, al) ->
        let n = lc n in
        note cx sp
          (if n.[0] = '@' then "src:table-variable" else if n.[0] = '#' then "src:temp" else if List.mem n cx.ctes then "src:cte-ref"
           else if String.length n > 4 && String.sub n 0 4 = "dbo." then "src:dbo-table" else if String.contains n '.' then "src:schema-table" else "src:table");
        { cx with own = lc (Option.value al ~default:(last_seg n)) :: cx.own }
    | P.Derived (q, al) ->
        note cx q.qspan "src:derived";
        query { cx with pos = "derived"; clause = "items"; own = [] } q;
        let al = lc al in
        let xml = List.filter_map (function P.Expr ({ e = P.Cast (_, ty); _ }, Some c) when base ty = "xml" -> Some (al ^ "." ^ lc c) | P.Expr _ | P.Assign _ -> None) q.items in
        { cx with own = al :: cx.own; xml = xml @ cx.xml }
    | P.Apply (f, args, al, cols) ->
        let f = lc f in
        let recv, m = match String.rindex_opt f '.' with Some i -> (String.sub f 0 i, String.sub f (i + 1) (String.length f - i - 1)) | None -> ("", f) in
        let ok = m = "nodes" && List.mem recv cx.xml in
        note cx sp (if ok then "src:nodes" else "src:function");
        List.iter (value { cx with clause = "from" }) args;
        let al = Option.map lc al in
        let xml = if ok then List.concat_map (fun c -> let c = lc c in c :: Option.to_list (Option.map (fun a -> a ^ "." ^ c) al)) cols else [] in
        { cx with own = Option.to_list al @ cx.own; xml = xml @ cx.xml }
  in
  let top pos = { pos; clause = "items"; own = []; xml = []; ctes = []; in_if = false } in
  let output sp = function
    | Some { P.cols; _ } -> add sp "st:output"; List.iter (value { (top "output") with own = [ "inserted"; "deleted" ] }) cols
    | None -> ()
  in
  let rec stmt (s : P.st) =
    let a = add s.sspan in
    match s.st with
    | P.Declare l ->
        List.iter
          (fun (n, ty, init) ->
            a "st:declare"; a ("type:" ^ base ty);
            if is_count n && not (List.mem (count_name n) int_locals) then a "e:count-local";
            Option.iter (fun y -> a "st:declare-init"; value (top "declare") y) init)
          l
    | P.Declare_table (_, cols) -> a "st:declare-table"; List.iter (fun (_, ty) -> a ("type:" ^ base ty)) cols
    | P.Set (n, y) when is_rowcount y ->
        if List.mem s.sspan good_sets && List.mem (count_name n) int_locals then a "st:set-rowcount" else a "st:set-rowcount-misplaced";
        if List.mem s.sspan orphan_sets || List.mem s.sspan reset_sets then a "st:select-counts-misplaced"
    | P.Set (n, { e = P.Sub q; _ }) -> a "st:set-sub"; if is_count n then a "e:count-local"; query (top "set") q
    | P.Set (n, y) -> a "st:set"; if is_count n then a "e:count-local"; value (top "set") y
    | P.Select q when count_select q -> a (if List.mem s.sspan good_selects then "st:select-counts" else "st:select-counts-misplaced")
    | P.Select q when List.exists (function P.Assign _ -> true | P.Expr _ -> false) q.items ->
        a "st:select-assign";
        List.iter (function P.Assign (n, _) -> if is_count n then a "e:count-local" | P.Expr _ -> ()) q.items;
        query (top "assign") q
    | P.Select q -> a "st:select"; query (top "stmt") q
    | P.Insert (t, cols, body, out) ->
        a (if t.[0] = '@' then "st:insert-table-variable" else "st:insert");
        if cols = None then a "st:insert-no-columns";
        (match body with
         | `Values rows -> a (if List.length rows > 1 then "st:insert-values-rows" else "st:insert-values"); List.iter (List.iter (value (top "values"))) rows
         | `Query q -> a "st:insert-select"; query (top "insert") q);
        output s.sspan out
    | P.Update (t, sets, fr, where, out) ->
        a "st:update";
        let cx = { (top "update") with own = [ lc (last_seg t) ] } in
        let cx = match fr with Some f -> a "st:update-from"; from cx s.sspan f | None -> cx in
        (* an update through a derived table or a variable's relation writes what its body names: another form *)
        (match fr with
         | Some (s0, js) ->
             List.iter
               (function
                 | P.Derived (_, al) when lc al = lc t -> a "st:update-derived-target"
                 | P.Tbl (n, al) when lc (Option.value al ~default:n) = lc t && n.[0] = '@' -> a "st:update-variable-target"
                 | P.Derived _ | P.Tbl _ | P.Apply _ -> ())
               (s0 :: List.map (fun (j : P.join) -> j.src) js)
         | None -> ());
        (* a count local assigned here is e:count-local too, beside the form's own refusal *)
        List.iter (fun (c, y) -> if c.[0] = '@' then (a "st:update-set-local"; if is_count c then a "e:count-local"); value { cx with clause = "set" } y) sets;
        Option.iter (cond { cx with clause = "where" }) where;
        output s.sspan out
    | P.Delete (t, fr, where, out) ->
        a "st:delete";
        let cx = { (top "delete") with own = [ lc (last_seg t) ] } in
        let cx = match fr with Some f -> a "st:delete-from"; from cx s.sspan f | None -> cx in
        Option.iter (cond { cx with clause = "where" }) where;
        output s.sspan out
    | P.If (c, t, e) -> a (if e = None then "st:if" else "st:if-else"); cond { (top "if") with in_if = true } c; stmt t; Option.iter stmt e
    | P.Block l -> a "st:block"; List.iter stmt l
    | P.Return None -> a "st:return"
    | P.Return (Some y) -> a "st:return-value"; value (top "return") y
    | P.Throw l -> a (if throw_ok l then "st:throw" else "st:throw-args"); List.iter (value (top "throw")) l
    | P.Exec (rc, _, args) ->
        a "st:exec";
        Option.iter (fun n -> a "st:exec-rc"; if is_count n then a "e:count-local") rc;
        List.iter
          (fun (f, (y : P.e), out) ->
            if f = None then a "st:exec-positional";
            if out then (a "st:exec-output"; match y.e with P.Prm n when is_count n -> a "e:count-local" | _ -> ());
            value (top "exec") y)
          args
    | P.Proc (_, params, body) ->
        a "st:proc";
        (* type:bigint is a local's type; a bigint formal is its own form, refused *)
        List.iter (fun (_, ty, out) -> a ("type:" ^ base ty); if base ty = "bigint" then a "formal:bigint"; if out then a "st:proc-output") params;
        stmt body
    | P.Set_option _ | P.Merge _ | P.Try _ | P.Tx _ | P.Unparsed _ -> (* refused by the allowlist *) ()
  in
  List.iter stmt sts;
  List.rev !acc
