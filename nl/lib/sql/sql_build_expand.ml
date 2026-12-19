(* the policy resolution of a (sql-queries ..) form; the items follow *)

(* Sql_build's diagnostic (code, prefix, fix title), never a copy *)
let policy_diag at msg = Sql_build.diag "policy" at msg

(* the (ocaml "F.nli") of the first top-level (import MOD ..) whose module is [m], as Core_parse reads it *)
let import_of (tops : Sexp.top list) m =
  List.find_map
    (fun (t : Sexp.top) ->
      match t.form.node with
      | List (Paren, [ h; { node = Atom (Ident, m'); _ }; { node = List (Paren, [ o; { node = Atom (String, f); _ } ]); _ } ])
        when Sexp.ident_name h = Some "import" && Sexp.ident_name o = Some "ocaml" && m' = m ->
          Sexp.string_value f
      | _ -> None)
    tops

(* the diagnostics of the .nli's malformed (sql-policy NAME ..) items (or of one whose name
   cannot be read), as the type checker reports them when it reads the .nli *)
let malformed_policy ~file text name =
  List.concat_map
    (fun (t : Sexp.top) ->
      if not (Sql_policy_item.is_policy t.form) then []
      else
        let named = match t.form.node with List (Paren, _ :: { node = Atom (Ident, n); _ } :: _) -> n = name | _ -> true in
        match Sql_policy_item.parse t.form with Error d when named -> [ d ] | _ -> [])
    (Reader.read_string ~file text).tops

let resolve ~file tops form =
  let pmod, pname, span, path = Sql_build.policy_ref form in
  let at = (span, path) in
  match import_of tops pmod with
  | None -> Error [ policy_diag at (Printf.sprintf "no (import %s (ocaml \"F.nli\")) in this file names the module of %s.%s" pmod pmod pname) ]
  | Some rel -> (
      let full = Nli.import_path ~file rel in
      match Source.read full with
      | exception Sys_error e ->
          (* Infer_top's wording: the reason without the path prefix *)
          let pre = full ^ ": " in
          let reason = if String.starts_with ~prefix:pre e then String.sub e (String.length pre) (String.length e - String.length pre) else e in
          Error [ policy_diag at (Printf.sprintf "cannot read %s: %s" rel reason) ]
      | text -> (
          match List.find_opt (fun (p : Sql_policy_item.t) -> p.name = pname) (Nli.policies ~file:full text) with
          | Some p -> Sql_build.load form p
          | None -> (
              match malformed_policy ~file:full text pname with
              | [] -> Error [ policy_diag at (Printf.sprintf "%s.%s: no policy %s in %s" pmod pname pname rel) ]
              | ds -> Error (ds @ [ policy_diag at (Printf.sprintf "%s.%s: the policy item in %s is malformed (its diagnostic is at the item)" pmod pname rel) ]))))

(* ---------- the expansion ---------- *)

module T = Sql_build_tree
module P = Sql_print_tsql

(* fault injection, only for the tests that make the second check (the policy check of a built text) refuse
   it (a test sets them and restores them): the tree after [lower], each printed text before it is written
   into an item *)
module For_tests = struct
  let tree : (T.query -> T.query) ref = ref Fun.id
  let printed : (P.printed -> P.printed) ref = ref Fun.id
  let items : (Sexp.t list -> Sexp.t list) ref = ref Fun.id
end

exception Gen of string

let gen fmt = Printf.ksprintf (fun m -> raise (Gen m)) fmt

(* a bug in nl, at the (query ..) form, naming the query *)
let ice_at ((span, path) : Loc.span * int list) name what =
  Diag.make ~code:"internal/ice" ~span ~path (Printf.sprintf "sql-queries query %s: %s" name what)

(* an nl string literal of [s] by the reader's own escapes (Sexp.decode_escape): quote, backslash and the control
   bytes escaped, every other byte (UTF-8 included) as written (OCaml's String.escaped writes
   \ddd, which nl does not read) *)
let lit s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7f -> Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let bare p = if String.length p > 0 && p.[0] = '@' then String.sub p 1 (String.length p - 1) else p

(* the nl type of a value of a column: integer int, bit bool, character string; a date/time row field
   string; binary only as a parameter, string *)
let nl_of_nty ~row (t : Sql_build.nty) =
  let base =
    match t.family with
    | Integer -> "int"
    | Bit -> "bool"
    | Character -> "string"
    | Datetime when row -> "string"
    | Binary when not row -> "string"
    | Datetime | Binary -> gen "a %s value of type %s has no nl type" (if row then "row" else "parameter") t.base
  in
  if t.nullable then "(option " ^ base ^ ")" else base

(* a placeholder's nl type and encoder from the type the printer printed *)
let nl_of_tsql : P.tsqltype -> string = function Int _ -> "int" | Bit -> "bool" | Nvarchar | Varchar | Varbinary -> "string"
let enc_of_tsql : P.tsqltype -> string = function Int _ -> "Sql.of-int" | Bit -> "Sql.of-bool" | Nvarchar | Varchar | Varbinary -> "Sql.of-string"

(* the policy's principal side as the Who module carries it *)
type who = {
  wmod : string;
  login : (string * string) list option;  (** Login's fields: name, nl type *)
  staff : (string * string) option;  (** the staff clause's field and its TYPE *)
  minted : (string * string) option;  (** the principal clause's placeholder and its TYPE *)
}

let who_of (pol : Sql_policy_item.t) (side : Sql_build.pside) wmod =
  let find g = List.find_map (fun (c : Sql_policy_item.clause) -> g c.c) pol.clauses in
  let login = Option.map (fun (l : Sql_build.plogin) -> List.map (fun (_, ph, t) -> (bare ph, nl_of_nty ~row:false { t with nullable = false })) l.lmatch) side.login in
  let staff = find (function Sql_policy_item.Staff_clause { param; ty; _ } -> Some (bare param, ty) | _ -> None) in
  let minted = find (function Sql_policy_item.Principal_param { param; ty } -> Some (bare param, ty) | _ -> None) in
  { wmod; login; staff = (if login = None then None else staff); minted }

let staff_fields w = match (w.login, w.staff) with Some l, Some (s, ty) -> Some (l @ [ (s, ty); ("target", "int") ]) | _ -> None
let record fs = "(record " ^ String.concat " " (List.map (fun (f, t) -> Printf.sprintf "(%s : %s)" f t) fs) ^ ")"

let who_text w =
  let ctors =
    Option.to_list (Option.map (fun l -> "(Login " ^ record l ^ ")") w.login)
    @ Option.to_list (Option.map (fun l -> "(Staff-as " ^ record l ^ ")") (staff_fields w))
    @ Option.to_list (Option.map (fun (_, ty) -> "(Minted " ^ ty ^ ")") w.minted)
  in
  if ctors = [] then gen "the principal module %s has no constructor" w.wmod;
  Printf.sprintf "(module %s\n  (type t\n    (| %s)))\n" w.wmod (String.concat "\n       " ctors)

(* a case's names: the literal val, the record prefix (l-, s-, m-; the tenant-free case has no principal field and
   takes m-, a prefix no param or item may start with), the Who constructor *)
let case_names (c : T.principal) =
  match c with
  | P_login -> ("by-login", "l-", Some "Login")
  | P_staff_as -> ("by-staff", "s-", Some "Staff-as")
  | P_minted -> ("by-minted", "m-", Some "Minted")
  | P_none -> ("by-none", "m-", None)

(* one input field: its name, nl type, key, encoder of [v]'s field, and the runner's value for it *)
type field = { fname : string; fty : string; key : string; enc : string; value : string }

let fields_of ~(who : who option) ~(nullable : string -> bool) ~p (pr : P.printed) =
  let _, pre, _ = case_names pr.case in
  List.map
    (fun (ph, ty, src) ->
      let plain f = Printf.sprintf "(%s (. v %s))" (enc_of_tsql ty) f in
      match src with
      | `Param n ->
          let f = pre ^ n in
          if nullable n then { fname = f; fty = "(option " ^ nl_of_tsql ty ^ ")"; key = ph; enc = Printf.sprintf "(Sql.of-option %s (. v %s))" (enc_of_tsql ty) f; value = Printf.sprintf "(. %s %s)" p n }
          else { fname = f; fty = nl_of_tsql ty; key = ph; enc = plain f; value = Printf.sprintf "(. %s %s)" p n }
      | `Const text ->
          let f = pre ^ ph in
          { fname = f; fty = nl_of_tsql ty; key = ph; enc = plain f; value = lit text }
      | `Principal x -> (
          let f = pre ^ x in
          let typed tyname = { fname = f; fty = tyname; key = ph; enc = Printf.sprintf "(%s-to-sql (. v %s))" tyname f; value = x } in
          match who with
          | None -> gen "@%s is a principal value under a tenant-free policy" ph
          | Some w -> (
              match (pr.case, w.staff, w.minted) with
              | P_staff_as, Some (s, ty), _ when s = x -> typed ty
              | P_minted, _, Some (m, ty) when m = x -> typed ty
              | P_minted, _, _ -> gen "@%s is no minted principal value" ph
              | P_none, _, _ -> gen "@%s is a principal value of the case none" ph
              | (P_login | P_staff_as), _, _ ->
                  let known = match pr.case with P_login -> Option.value w.login ~default:[] | _ -> Option.value (staff_fields w) ~default:[] in
                  if not (List.mem_assoc x known) then gen "@%s is no field of Who.%s" ph (match pr.case with P_login -> "Login" | _ -> "Staff-as");
                  { fname = f; fty = nl_of_tsql ty; key = ph; enc = plain f; value = x })))
    pr.params

type kind = Read | Write | Counted of int | Returning

(* a batch with no returned identity reports its steps' counts c1 .. cn; one with it, the identity's row *)
let kind_of (b : T.body) (pr : P.printed) =
  match (pr.ctor, b) with
  | Read_query, _ -> Read
  | Write_query, _ -> Write
  | Batch_query, T.Batch { returned = None; steps; _ } ->
      let n = List.length steps in
      if List.map fst pr.rows <> List.init n (fun i -> Printf.sprintf "c%d" (i + 1)) then gen "the counted batch's rows are not c1 .. c%d" n;
      Counted n
  | Batch_query, T.Batch { returned = Some _; _ } -> if List.length pr.rows <> 1 then gen "a returning batch with %d row fields" (List.length pr.rows) else Returning
  | Batch_query, T.Single _ -> gen "a batch text of a single statement"

let mapped f = String.map (fun c -> if c = '-' then '_' else c) f

(* the row type in a nested module Row, as the counts in Counts: a field name is unique per module, so a
   row field may share a param's name (select notebook_id .. where notebook_id = @notebook_id) *)
let row_module rows =
  Printf.sprintf "(module Row\n    (type row (record %s) (derive sql-row)))"
    (String.concat " " (List.map (fun (f, t) -> Printf.sprintf "(%s : %s (key %s))" f (nl_of_nty ~row:true t) (lit (mapped f))) rows))

let counts_module n =
  let cs = List.init n (fun i -> Printf.sprintf "c%d" (i + 1)) in
  let sum = List.fold_right (fun c acc -> match acc with None -> Some (Printf.sprintf "(. r %s)" c) | Some a -> Some (Printf.sprintf "(+ (. r %s) %s)" c a)) cs None in
  Printf.sprintf "(module Counts\n    (type row (record %s) (derive sql-row))\n    (fn total ((r : row)) : int %s))"
    (String.concat " " (List.map (fun c -> Printf.sprintf "(%s : int (key %s))" c (lit c)) cs))
    (Option.get sum)

(* the runner's own names: c, who, p unless a Who field (a pattern binds it) takes one *)
let runner_names who =
  let taken =
    match who with
    | None -> []
    | Some w -> List.map fst (Option.value w.login ~default:[]) @ List.map fst (Option.value (staff_fields w) ~default:[]) @ Option.to_list (Option.map fst w.minted)
  in
  let pick l = List.find (fun x -> not (List.mem x taken)) l in
  (pick [ "c"; "conn"; "the-conn" ], pick [ "who"; "principal"; "the-who" ], pick [ "p"; "ps"; "the-params" ])

let query_text ~(who : who option) ~allows (c : Sql_build.checked) (tree : T.query) (prs : P.printed list) =
  let b = Buffer.create 4096 in
  let add fmt = Printf.bprintf b fmt in
  let cn, wn, pn = runner_names who in
  let ps = Sql_build.params c in
  let nullable n = List.exists (fun (n', _, (t : Sql_build.nty)) -> n' = n && t.nullable) ps in
  if List.length tree.texts <> List.length prs then gen "%d texts printed for %d cases" (List.length prs) (List.length tree.texts);
  let kinds = List.sort_uniq compare (List.map2 (fun (_, b) pr -> kind_of b pr) tree.texts prs) in
  let kind = match kinds with [ k ] -> k | _ -> gen "the texts of one query are of %d kinds" (List.length kinds) in
  let rows = match prs with pr :: rest -> if List.exists (fun (x : P.printed) -> x.rows <> pr.rows) rest then gen "the texts' rows differ" else pr.rows | [] -> gen "no text" in
  add "(module %s\n" (Sql_build.module_name c);
  (* params: as written, typed by the printed type of their placeholder *)
  (match ps with
   | [] -> add "  (type params unit)\n"
   | _ ->
       let ty_of n =
         match List.find_map (fun (pr : P.printed) -> List.find_map (fun (_, ty, src) -> if src = `Param n then Some ty else None) pr.params) prs with
         | Some ty -> if nullable n then "(option " ^ nl_of_tsql ty ^ ")" else nl_of_tsql ty
         | None -> gen "(param %s) is in no printed text" n
       in
       add "  (type params %s)\n" (record (List.map (fun (n, _, _) -> (n, ty_of n)) ps)));
  let row_t, mode, decoder, conflict =
    match kind with
    | Read -> add "  %s\n" (row_module rows); ("Row.row", "Sql.read", "Row.row-of-sql", "")
    | Write -> ("unit", "(Sql.write Sql.any-conflict)", "Sql.no-rows", " Sql.any-conflict-of-sql")
    | Counted n -> add "  %s\n" (counts_module n); ("Counts.row", "(Sql.write Sql.any-conflict)", "Counts.row-of-sql", " Sql.any-conflict-of-sql")
    | Returning -> add "  %s\n" (row_module rows); ("Row.row", "(Sql.write Sql.any-conflict)", "Row.row-of-sql", " Sql.any-conflict-of-sql")
  in
  let ctor = match kind with Read -> "Mssql.read-query" | Write -> "Mssql.write-query" | Counted _ | Returning -> "Mssql.batch-query" in
  let allow = String.concat "" (List.map (fun (n, r) -> Printf.sprintf " (lint-allow %s %s)" n (lit r)) allows) in
  let arms =
    List.map
      (fun (pr : P.printed) ->
        let v, _, _ = case_names pr.case in
        let fs = fields_of ~who ~nullable ~p:pn pr in
        let input =
          match fs with
          | [] -> ("unit", "Sql.no-params", "[]", "()")
          | _ ->
              add "  (type %s-in (record %s))\n" v (String.concat " " (List.map (fun f -> Printf.sprintf "(%s : %s (key %s))" f.fname f.fty (lit f.key)) fs));
              add "  (fn %s-in-to-sql ((v : %s-in)) : (list (tuple string Sql.value))\n    [%s])\n" v v
                (String.concat " " (List.map (fun f -> Printf.sprintf "(tuple %s %s)" (lit f.key) f.enc) fs));
              add "  (val %s-in-sql-types : (list (tuple string Sql.sqltype))\n    [%s])\n" v
                (String.concat " " (List.map2 (fun f (_, ty, _) -> Printf.sprintf "(tuple %s %s)" (lit f.key) (P.sqltype_sexp ty)) fs pr.params));
              (v ^ "-in", v ^ "-in-to-sql", v ^ "-in-sql-types", "{" ^ String.concat " " (List.map (fun f -> f.fname ^ " " ^ f.value) fs) ^ "}")
        in
        let in_t, enc, tys, value = input in
        add "  (val %s : (Mssql.query %s %s %s)%s\n    (%s %s %s %s %s%s))\n" v in_t row_t mode allow ctor (lit pr.text) enc tys decoder conflict;
        let call =
          match kind with
          | Read -> Printf.sprintf "(Mssql.fetch %s %s %s)" cn v value
          | Write -> Printf.sprintf "(Mssql.exec-count %s %s %s)" cn v value
          | Returning -> Printf.sprintf "(Mssql.exec %s %s %s)" cn v value
          | Counted _ ->
              Printf.sprintf "(Outcome.map (lambda ((rs : (list Counts.row))) (List.fold_left (lambda ((n : int) (r : Counts.row)) (+ n (Counts.total r))) 0 rs)) (Mssql.exec %s %s %s))" cn v value
        in
        (pr.case, call))
      prs
  in
  let conn_t, result_t =
    match kind with
    | Read -> ("(Mssql.conn k)", "(result (list Row.row) Sql.error)")
    | Write | Counted _ -> ("(Mssql.conn Sql.rw)", "(Outcome.t int (Sql.write-error Sql.any-conflict))")
    | Returning -> ("(Mssql.conn Sql.rw)", "(Outcome.t (list Row.row) (Sql.write-error Sql.any-conflict))")
  in
  let fn = match kind with Read -> "fetch" | _ -> "run" in
  (* with no params no call reads the params value: its binder is a wildcard, the runner's type unchanged *)
  let pn = match ps with [] -> "_" | _ -> pn in
  (match (who, arms) with
   | None, [ (T.P_none, call) ] -> add "  (fn %s ((%s : %s) (%s : params)) : %s\n    (borrow %s)\n    %s))\n" fn cn conn_t pn result_t cn call
   | None, _ -> gen "a tenant-free query has %d texts" (List.length arms)
   | Some w, _ ->
       let want =
         Option.to_list (Option.map (fun _ -> T.P_login) w.login) @ Option.to_list (Option.map (fun _ -> T.P_staff_as) (staff_fields w)) @ Option.to_list (Option.map (fun _ -> T.P_minted) w.minted)
       in
       if List.map fst arms <> want then gen "the texts' cases are not the constructors of %s" w.wmod;
       let pat (case : T.principal) =
         match case with
         | P_login -> Printf.sprintf "(%s.Login {%s})" w.wmod (String.concat " " (List.map fst (Option.get w.login)))
         | P_staff_as -> Printf.sprintf "(%s.Staff-as {%s})" w.wmod (String.concat " " (List.map fst (Option.get (staff_fields w))))
         | P_minted -> Printf.sprintf "(%s.Minted %s)" w.wmod (fst (Option.get w.minted))
         | P_none -> gen "the case none under a principal"
       in
       add "  (fn %s ((%s : %s) (%s : %s.t) (%s : params)) : %s\n    (borrow %s)\n    (match %s\n%s)))\n" fn cn conn_t wn w.wmod pn result_t cn wn
         (String.concat "\n" (List.map (fun (case, call) -> Printf.sprintf "      (%s\n       %s)" (pat case) call) arms)));
  Buffer.contents b

(* the generated text as forms, every node at [span] (a diagnostic inside lands on the (query ..) form) *)
let forms_of ~span text =
  let r = Reader.read_string ~file:"<sql-queries>" text in
  (match r.diags with d :: _ -> gen "the generated text does not read: %s" d.message | [] -> ());
  let rec stamp (t : Sexp.t) : Sexp.t =
    { t with span; node = (match t.node with List (b, l) -> List (b, List.map stamp l) | a -> a) }
  in
  List.map (fun (t : Sexp.top) -> stamp t.form) r.tops

let build_query ~who c =
  let at = Sql_build.span c in
  let name = Sql_build.name c in
  match
    let tree = !For_tests.tree (T.lower c) in
    let prs = List.map !For_tests.printed (P.print tree) in
    !For_tests.items (forms_of ~span:(fst at) (query_text ~who ~allows:(Sql_build.lint_allows c) c tree prs))
  with
  | [] -> Error (ice_at at name "the expansion is empty: a validated query yields at least one item")
  | items -> Ok items
  | exception T.Internal m -> Error (ice_at at name ("the builder failed: " ^ m))
  | exception Gen m -> Error (ice_at at name ("the expansion failed: " ^ m))
  | exception e -> Error (ice_at at name ("an unexpected exception: " ^ Printexc.to_string e))

let principal_clause (s : Sexp.t) =
  match s.node with
  | List (_, kids) -> List.find_opt (fun (k : Sexp.t) -> match k.node with List (Paren, h :: _) -> Sexp.ident_name h = Some "principal" | _ -> false) kids
  | Atom _ -> None

let principal_key m = "(principal " ^ m ^ ")"

(* the built items name the principal TYPE's module (the staff clause's, the minted principal's), so a
   module of the file that defines it comes before the form; one defined only below is one diagnostic at the form,
   not type/unbound at generated items. A module the file does not define (an import, the prelude) is not judged *)
let type_module_below ~tops (s : Sexp.t) (w : who) =
  let here = match s.path with i :: _ -> i | [] -> max_int in
  let defined_at m =
    List.concat
      (List.mapi
         (fun i (t : Sexp.top) ->
           match t.form.node with
           | List (Paren, h :: { node = Atom (Ident, m'); _ } :: _) when Sexp.ident_name h = Some "module" && m' = m -> [ i ]
           | _ -> [])
         tops)
  in
  List.find_map
    (fun (_, ty) ->
      match String.rindex_opt ty '.' with
      | None -> None
      | Some k ->
          let m = String.sub ty 0 k in
          let at = defined_at m in
          if at <> [] && List.for_all (fun i -> i > here) at then
            Some
              (policy_diag (s.span, s.path)
                 (Printf.sprintf "the principal type %s names the module %s, defined below this form: define (module %s ..) above the (sql-queries ..) form, the built items name it" ty m m))
          else None)
    (Option.to_list w.staff @ Option.to_list w.minted)

(* the modules a form writes, as emit spells them (Mlname.user_module, the module namespace's rule): a
   [seen] key or a form's name -> (what the user wrote, the OCaml module) *)
let written_module key =
  let pre = "(principal " in
  if String.starts_with ~prefix:pre key then (key, Mlname.user_module (String.sub key (String.length pre) (String.length key - String.length pre - 1)))
  else ("query " ^ key, Mlname.user_module (String.capitalize_ascii key))

(* two modules emitted under one OCaml name (query a-b and a_b; (principal Who_x) and query who-x; a query
   or principal and a top-level (module ..) or (functor ..) of the file) are sql/build-duplicate at the later form.
   Exact repeats keep their own diagnostics (duplicate_query, duplicate_principal) *)
let mangled_dups ~tops ~seen (s : Sexp.t) names =
  let here = match s.path with i :: _ -> i | [] -> max_int in
  let dup at fmt = Printf.ksprintf (fun m -> Sql_build.diag "duplicate" at m) fmt in
  let user =
    List.concat
      (List.mapi
         (fun i (t : Sexp.top) ->
           match t.form.node with
           | List (Paren, h :: { node = Atom (Ident, m); _ } :: _) when Sexp.ident_name h = Some "module" || Sexp.ident_name h = Some "functor" ->
               [ (i, m, (t.form.span, t.form.path)) ]
           | _ -> [])
         tops)
  in
  let rec within acc = function
    | [] -> []
    | (k, at) :: rest -> (
        let what, ml = written_module k in
        let earlier = List.filter (fun (k', _) -> k' <> k) (acc @ seen) in
        let clash = List.find_opt (fun (k', _) -> snd (written_module k') = ml) earlier in
        let ufirst = List.find_opt (fun (i, m, _) -> i < here && Mlname.user_module m = ml) user in
        match (clash, ufirst) with
        | Some (k', at'), _ ->
            dup at "%s is emitted as the OCaml module %s, as %s is (at %s): rename one" what ml (fst (written_module k')) (Sql_build.where_ at') :: within (acc @ [ (k, at) ]) rest
        | None, Some (_, m, at') -> dup at "%s is emitted as the OCaml module %s, as (module %s ..) is (at %s): rename one" what ml m (Sql_build.where_ at') :: within (acc @ [ (k, at) ]) rest
        | None, None -> within (acc @ [ (k, at) ]) rest)
  in
  let later =
    List.filter_map
      (fun (i, m, at) ->
        if i <= here then None
        else
          Option.map
            (fun (k, at') -> dup at "(module %s ..) is emitted as the OCaml module %s, as %s of the sql-queries form at %s is: rename one" m (Mlname.user_module m) (fst (written_module k)) (Sql_build.where_ at'))
            (List.find_opt (fun (k, _) -> snd (written_module k) = Mlname.user_module m) names))
      user
  in
  within [] names @ later

let expand ~file ~tops ~seen (s : Sexp.t) =
  match Sql_build.parse s with
  | Error ds -> ([], ds, [])
  | Ok form -> (
      let qnames = Sql_build.query_names form in
      let dups = List.filter_map (fun (n, at) -> Option.map (fun first -> Sql_build.duplicate_query n ~first at) (List.assoc_opt n seen)) qnames in
      (* a (principal M) of an earlier form of the file: its key "(principal M)" is no query name *)
      let pnames = Option.to_list (Sql_build.principal_site form) in
      let pdups = List.filter_map (fun (m, at) -> Option.map (fun first -> Sql_build.duplicate_principal m ~first at) (List.assoc_opt (principal_key m) seen)) pnames in
      let names = List.map (fun (m, at) -> (principal_key m, at)) pnames @ qnames in
      (* a query's or the principal's module named like a prelude module (a root module cannot
         take its name, and the expansion would re-bind the prelude's) *)
      let prelude =
        List.filter_map
          (fun (k, at) ->
            let what, _ = written_module k in
            let m = if String.starts_with ~prefix:"(principal " k then String.sub k 11 (String.length k - 12) else String.capitalize_ascii k in
            if List.mem m Nli.prelude_modules then Some (Sql_build.diag "duplicate" at (Printf.sprintf "%s is emitted as the module %s, a prelude module: rename it" what m))
            else
              (* or under an OCaml name the runtime library owns (the runner's Nl_rt_mssql) *)
              let ml = snd (written_module k) in
              if Mlname.runtime_owned ml then
                Some (Sql_build.diag "duplicate" at (Printf.sprintf "%s is emitted as the OCaml module %s, a name reserved for the nl runtime: rename it" what ml))
              else None)
          names
      in
      let dups = dups @ pdups @ prelude in
      let dups = if dups <> [] then dups else mangled_dups ~tops ~seen s names in
      let perrs = Sql_build.parse_errors form in
      if dups <> [] then ([], perrs @ dups, names)
      else
        match resolve ~file tops form with
        | Error ds -> ([], perrs @ ds, names)
        | Ok loaded -> (
            match Sql_build.validate loaded form with
            | Error ds -> ([], ds, names)
            | Ok qs -> (
                let pol = Sql_build.loaded_policy loaded in
                let side = match qs with c :: _ -> Sql_build.principal c | [] -> None in
                let who, who_items =
                  match (Sql_build.principal_module form, side, principal_clause s) with
                  | Some m, Some side, Some pc -> (
                      let w = who_of pol side m in
                      match forms_of ~span:pc.span (who_text w) with
                      | items -> (Some w, Ok [ (pc.path, items) ])
                      | exception Gen msg -> (Some w, Error (ice_at (pc.span, pc.path) m ("the principal module failed: " ^ msg))))
                  | None, None, _ -> (None, Ok [])
                  | _ -> (None, Error (ice_at (s.span, s.path) "-" "the principal module and the policy's principal side disagree"))
                in
                match Option.bind who (type_module_below ~tops s) with
                | Some d -> ([], [ d ], names)
                | None -> (
                    let built = List.map (fun c -> (Sql_build.span c, build_query ~who c)) qs in
                    let ok = List.filter_map (fun ((_, path), r) -> match r with Ok items -> Some (path, items) | Error _ -> None) built in
                    let ds = List.filter_map (fun (_, r) -> match r with Error d -> Some d | Ok _ -> None) built in
                    match who_items with
                    | Ok w -> (w @ ok, ds, names)
                    | Error d -> (ok, d :: ds, names)))))

(* ---------- a second-check refusal of a built text is a bug in nl ---------- *)

let rec subtree (sx : Sexp.t) = function
  | [] -> Some sx
  | i :: rest -> ( match sx.node with List (_, kids) when i >= 0 && i < List.length kids -> subtree (List.nth kids i) rest | _ -> None)

let rec is_prefix a b = match (a, b) with [], _ -> true | x :: a, y :: b -> x = y && is_prefix a b | _ -> false

(* the literal val ([by-CASE]) on the way to the node at [path] in the expanded forms *)
let case_at (expanded : Sexp.t list) path =
  let rec walk (x : Sexp.t) =
    if not (is_prefix x.path path) then None
    else
      let here =
        match x.node with
        | List (Paren, h :: { node = Atom (Ident, n); _ } :: _) when Sexp.ident_name h = Some "val" && String.starts_with ~prefix:"by-" n && not (String.ends_with ~suffix:"-sql-types" n) ->
            Some (String.sub n 3 (String.length n - 3))
        | _ -> None
      in
      match x.node with
      | List (_, kids) -> ( match List.find_map walk kids with Some c -> Some c | None -> here)
      | Atom _ -> here
  in
  List.find_map walk expanded

let reclassify ?(explained = []) (tops : Sexp.top list) ~expanded (ds : Diag.t list) =
  (* a principal-type refusal at a form whose TYPE premise the driver reported (Sql_build_premise.after) *)
  let explained_here (d : Diag.t) =
    d.code = "sql/policy-principal-type" && match d.primary.origin with Some ("sql-queries", i :: _) -> List.mem i explained | _ -> false
  in
  (* one internal/ice per query, naming every principal case the second check refused; its
     message is the first refusal's, each distinct refusal a note *)
  let rank c = match c with "login" -> 0 | "staff" -> 1 | "minted" -> 2 | "none" -> 3 | _ -> 4 in
  let groups = Hashtbl.create 8 in
  let mk = ref [] in
  List.iter
    (fun (d : Diag.t) ->
      if not (explained_here d) then
      match d.primary.origin with
      | Some ("sql-queries", qpath)
        when d.severity = Error && String.starts_with ~prefix:"sql/" d.code && d.code <> "sql/policy-write-set" ->
          let name =
            match qpath with
            | i :: rest -> (
                match Option.bind (List.nth_opt tops i) (fun (t : Sexp.top) -> subtree t.form rest) with
                | Some { node = List (Paren, _ :: { node = Atom (Ident, n); _ } :: _); _ } -> n
                | _ -> "?")
            | [] -> "?"
          in
          let case = Option.value (case_at expanded d.primary.path) ~default:"?" in
          let note = (d.primary.span, d.primary.path, d.code ^ ": " ^ d.message) in
          (match Hashtbl.find_opt groups qpath with
           | Some (cases, notes) ->
               if not (List.mem case !cases) then cases := !cases @ [ case ];
               if not (List.exists (fun (_, _, n) -> n = d.code ^ ": " ^ d.message) !notes) then notes := !notes @ [ note ]
           | None ->
               let cases = ref [ case ] and notes = ref [ note ] in
               Hashtbl.add groups qpath (cases, notes);
               mk :=
                 (fun () ->
                   let cs = String.concat ", " (List.stable_sort (fun a b -> compare (rank a) (rank b)) !cases) in
                   Diag.make ~code:"internal/ice" ~span:d.primary.span ~path:qpath ~secondary:!notes
                     (Printf.sprintf "sql-queries query %s (%s): the second check refused the built text: %s: %s" name cs d.code d.message))
                 :: !mk)
      | _ -> mk := (fun () -> d) :: !mk)
    ds;
  List.rev_map (fun f -> f ()) !mk

(* the copies of one diagnostic that the principal cases of a query share (same code, severity, message and
   query) are one; the first is kept *)
let once_per_query (ds : Diag.t list) =
  let seen = Hashtbl.create 8 in
  List.filter
    (fun (d : Diag.t) ->
      match d.primary.origin with
      | Some ("sql-queries", qpath) ->
          let k = (d.code, d.severity, d.message, qpath) in
          if Hashtbl.mem seen k then false else (Hashtbl.add seen k (); true)
      | _ -> true)
    ds

(* ---------- the built queries of a file, for nl audit --sql and nl expand --sql-texts ---------- *)

type built = { at : Loc.span * int list; policy : string; name : string; query : T.query; printed : P.printed list }

let built_queries ~file (tops : Sexp.top list) =
  List.concat_map
    (fun (t : Sexp.top) ->
      if not (Sql_build.is_form t.form) then []
      else
        match Result.bind (Sql_build.parse t.form) (fun form -> Result.bind (resolve ~file tops form) (fun l -> Result.map (fun qs -> (l, qs)) (Sql_build.validate l form))) with
        | Error _ -> []
        | Ok (loaded, qs) ->
            let policy = (Sql_build.loaded_policy loaded).name in
            List.filter_map
              (fun c ->
                match T.lower c with
                | exception _ -> None
                | query -> (
                    match P.print query with
                    | exception _ -> None
                    | printed -> Some { at = Sql_build.span c; policy; name = Sql_build.name c; query; printed }))
              qs)
    tops

let case_file = function T.P_login -> "login" | T.P_staff_as -> "staff" | T.P_minted -> "minted" | T.P_none -> "none"
let case_scope = function T.P_login -> "login" | T.P_staff_as -> "staff-as" | T.P_minted -> "minted" | T.P_none -> "none"

let summary (b : built) =
  let tname (o : T.occ) = o.t.tname in
  let stmt = function
    | T.Select { src; _ } -> "select " ^ tname src.first
    | T.Count { src; _ } -> "count " ^ tname src.first
    | T.Update { target; _ } -> "update " ^ tname target
    | T.Delete { target; _ } -> "delete " ^ tname target
    | T.Insert { into; _ } | T.Insert_select { into; _ } -> "insert " ^ into.tname
  in
  let what =
    match b.query.texts with
    | (_, T.Single s) :: _ -> stmt s
    | (_, T.Batch { steps = [ (_, s) ]; _ }) :: _ -> stmt s
    | (_, T.Batch { steps; _ }) :: _ -> "steps " ^ String.concat ", " (List.map (fun (_, s) -> stmt s) steps)
    | [] -> "nothing"
  in
  Printf.sprintf "built %s %s: %s (%s)" b.policy b.name what (String.concat ", " (List.map (fun (c, _) -> case_scope c) b.query.texts))
