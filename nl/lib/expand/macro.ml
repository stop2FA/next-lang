type frag = Ident | Expr | Type | Pat | Block
type pat =
  | PVar of string * frag option
  | PWild
  | PLit of string
  | PAtom of Sexp.atom_kind * string
  | PList of Sexp.bracket * pat_elem list
and pat_elem = Single of pat | Ellipsis of pat

type tmpl = Sexp.t
type clause = { pat : pat; tmpl : Sexp.t; span : Loc.span }
type t = {
  name : string; usage : string; literals : string list; clauses : clause list;
  def_span : Loc.span; def_module : string list; def_path : int list;
}

let core_forms =
  [ "fn"; "val"; "type"; "module"; "functor"; "sig"; "open"; "require"; "import"; "defmacro"; "splice";
    "test"; "test-io"; "property"; "example"; "measure"; "qualifier"; "pred"; "invariant"; "lemma"; "lambda"; "let"; "let?";
    "letrec"; "if"; "match"; "do"; "parallel"; "set!"; "deref"; "assert"; "assume"; "unreachable"; "todo";
    "unsafe_sendable"; "tuple"; "record"; "gadt"; "derive"; "with"; "as"; "or"; "and"; "not"; "mutable";
    "sendable"; "sql-queries" ]

let prelude_macros = [ "when"; "unless"; "cond"; "->"; "->>"; "fail" ]

let operators =
  [ "+"; "-"; "*"; "/"; "mod"; "+."; "-."; "*."; "/."; "**"; "="; "<>"; "<"; "<="; ">"; ">="; "and"; "or";
    "not"; "=>"; "<=>"; "^"; "@"; "::"; "neg"; "negf" ]

(* Built-in type names and boolean literals: lowercase words that are not values. *)
let builtin_words =
  [ "int"; "float"; "string"; "char"; "bool"; "unit"; "list"; "option"; "result"; "ref"; "array";
    "atomic"; "mutex"; "true"; "false"; "|"; ".." ]

(* expand/usage-mismatch is emitted by validate_usage, not by [parse]. *)

let frag_of_string = function
  | "ident" -> Some Ident | "expr" -> Some Expr | "type" -> Some Type | "pat" -> Some Pat
  | "block" -> Some Block | _ -> None

let ( let* ) = Result.bind
let is_ellipsis (s : Sexp.t) = match s.node with Atom (Ident, "...") -> true | _ -> false
let head_is name (s : Sexp.t) =
  match s.node with List (_, h :: _) -> Sexp.ident_name h = Some name | _ -> false

(* ---- default template binders ---- *)

let default_binders_of (s : Sexp.t) : string list = List.filter_map Sexp.ident_name (Core_walk.binders s)

let rec all_nodes (s : Sexp.t) = s :: (match s.node with List (_, l) -> List.concat_map all_nodes l | _ -> [])

(* ---- pattern parsing ---- *)

type perr = string * Sexp.t  (* message, offending node *)

let rec parse_pat ~literals (s : Sexp.t) : (pat, perr) result =
  match s.node with
  | Atom (Ident, "_") -> Ok PWild
  | Atom (Ident, x) when List.mem x literals -> Ok (PLit x)
  | Atom (Ident, x) when x <> "" && x.[0] = ':' -> Ok (PAtom (Ident, x))
  | Atom (Ident, x) -> (
      match String.rindex_opt x ':' with
      | Some i -> (
          let v = String.sub x 0 i and f = String.sub x (i + 1) (String.length x - i - 1) in
          match frag_of_string f with
          | Some fr -> Ok (PVar (v, Some fr))
          | None -> Error (Printf.sprintf "unknown fragment `%s` in pattern variable `%s`" f x, s))
      | _ -> Ok (PVar (x, None)))
  | Atom (k, x) -> Ok (PAtom (k, x))
  | List (br, elems) ->
      let* es = parse_elems ~literals elems in
      Ok (PList (br, es))

and parse_elems ~literals elems =
  let rec go seen acc = function
    | [] -> Ok (List.rev acc)
    | e :: _ when is_ellipsis e -> Error ("`...` must follow a pattern element", e)
    | e :: rest -> (
        let* p = parse_pat ~literals e in
        match rest with
        | d :: rest' when is_ellipsis d ->
            if seen then Error ("at most one `...` per pattern list", d)
            else go true (Ellipsis p :: acc) rest'
        | _ -> go seen (Single p :: acc) rest)
  in
  go false [] elems

(* pattern variable -> ellipsis depth *)
let rec pat_vars depth p =
  match p with
  | PVar (x, _) -> [ (x, depth) ]
  | PWild | PLit _ | PAtom _ -> []
  | PList (_, es) ->
      List.concat_map
        (function Single q -> pat_vars depth q | Ellipsis q -> pat_vars (depth + 1) q)
        es

(* ---- template checks ---- *)

let has_defmacro (t : Sexp.t) = List.exists (head_is "defmacro") (all_nodes t)

(* Walk the template, calling [f name depth ~key] on each identifier; [key] marks record
   field positions (`{f v ...}`, `{r with f v ...}`, `(. r f)`), which the unbound check
   skips but the depth check does not. The `(... ...)` escape is literal: not walked. *)
let walk_template (t : Sexp.t) (f : string -> int -> key:bool -> unit) =
  let keys = ref [] in
  List.iter
    (fun (n : Sexp.t) ->
      match n.node with
      | List (Paren, ({ node = Atom (Ident, l); _ } as h) :: c :: _) when Sexp.ident_name c = Some ":" && Core_parse.is_label l ->
          (* a label declaration [(~x : T)] (a parameter, an arrow component): the label is no
             reference; the parameter's binder is a template binder *)
          keys := h :: !keys
      | List (Paren, [ h; _; fld ]) when Sexp.ident_name h = Some "." -> keys := fld :: !keys
      | List (Brace, l) ->
          let l = List.filter (fun e -> not (is_ellipsis e)) l in
          let start = match l with _ :: w :: _ when Sexp.ident_name w = Some "with" -> 2 | _ -> 0 in
          List.iteri (fun i e -> if i >= start && (i - start) mod 2 = 0 then keys := e :: !keys) l
      | _ -> ())
    (all_nodes t);
  let rec node depth (s : Sexp.t) =
    match s.node with
    | Atom (Ident, x) -> if x <> "..." then f x depth ~key:(List.memq s !keys)
    | Atom _ -> ()
    | List (Paren, [ a; b ]) when is_ellipsis a && is_ellipsis b -> ()
    | List (_, l) -> elems depth l
  and elems depth = function
    | [] -> ()
    | e :: rest when is_ellipsis e -> elems depth rest
    | e :: rest ->
        let rec count n = function d :: r when is_ellipsis d -> count (n + 1) r | r -> (n, r) in
        let k, rest' = count 0 rest in
        node (depth + k) e;
        elems depth rest'
  in
  node 0 t

let is_operator_like x = List.mem x operators

let skip_ident ~literals ~known_globals ~binders x =
  x = "_" || x = "..." || x = ""
  || (match x.[0] with 'A' .. 'Z' | ':' -> true | _ -> false)
  || String.contains x '.'
  || List.mem x literals || List.mem x core_forms || List.mem x prelude_macros
  || is_operator_like x || List.mem x builtin_words || List.mem x known_globals || List.mem x binders

(* ---- defmacro parsing ---- *)

let string_of_atom (s : Sexp.t) =
  match s.node with
  | Atom (String, l) -> Some (match Sexp.string_value l with Some v -> v | None -> l)
  | _ -> None

let parse ?(binders_of = default_binders_of) ?(module_path = []) ~known_globals (top : Sexp.top) :
    (t, Diag.t list) result =
  let form = top.form in
  let diags = ref [] in
  let report ?(at = form) code msg =
    diags := Diag.make ~code ~span:at.Sexp.span ~path:at.Sexp.path msg :: !diags
  in
  let bad ?at msg = report ?at "expand/bad-shape" msg in
  let result =
    match form.node with
    | List (_, h :: name :: rest) when Sexp.ident_name h = Some "defmacro" -> (
        match Sexp.ident_name name with
        | None -> bad ~at:name "macro name must be an identifier"; None
        | Some mname ->
            (* options *)
            let usage = ref None and lits = ref None in
            let seen = ref [] in
            let set ~at r v kw =
              if !r <> None then bad ~at (Printf.sprintf "duplicate %s" kw) else r := Some v
            in
            let rec opts = function
              | k :: v :: tl when (match Sexp.ident_name k with Some s -> String.length s > 0 && s.[0] = ':' | None -> false) -> (
                  let kw = Option.get (Sexp.ident_name k) in
                  seen := kw :: !seen;
                  (match kw with
                  | ":usage" -> (
                      match string_of_atom v with
                      | Some d -> set ~at:k usage d kw
                      | None -> bad ~at:v ":usage takes a string")
                  | ":literals" -> (
                      match v.node with
                      | List (Paren, l) when List.for_all (fun x -> Sexp.ident_name x <> None) l ->
                          set ~at:k lits (List.filter_map Sexp.ident_name l) kw
                      | _ -> bad ~at:v ":literals takes a list of identifiers")
                  | ":doc" -> bad ~at:k "unknown option :doc (:usage is the macro's example)"
                  | _ -> bad ~at:k (Printf.sprintf "unknown option %s" kw));
                  opts tl)
              | [ k ] when (match Sexp.ident_name k with Some s -> String.length s > 0 && s.[0] = ':' | None -> false) ->
                  (* a keyword with no value is bad-shape only (no extra missing-usage) *)
                  seen := Option.get (Sexp.ident_name k) :: !seen;
                  bad ~at:k "option is missing its value"; []
              | l -> l
            in
            let clause_forms = opts rest in
            if not (List.mem ":usage" !seen) then
              report "expand/missing-usage" (Printf.sprintf "macro `%s` needs :usage, one call form" mname);
            let literals = Option.value !lits ~default:[] in
            if clause_forms = [] then bad "defmacro needs at least one (pattern template) clause";
            let check_clause (cl : clause) =
              let vars = pat_vars 0 cl.pat in
              let rec dups = function
                | [] -> ()
                | (x, _) :: r ->
                    if List.mem_assoc x r then
                      report ~at:form "expand/bad-shape" (Printf.sprintf "pattern variable `%s` bound twice" x)
                    else ();
                    dups (List.filter (fun (y, _) -> y <> x) r)
              in
              dups vars;
              if has_defmacro cl.tmpl then
                report "expand/macro-generating-macro"
                  (Printf.sprintf "template of `%s` contains a defmacro" mname)
              else begin
              let binders = List.concat_map binders_of (all_nodes cl.tmpl) in
              let seen_depth = ref [] and seen_unbound = ref [] in
              walk_template cl.tmpl (fun x0 d ~key ->
                  (* a call label [~x:] / [?x:] is literal template text; a
                     pun [~x] / [?x] refers to [x] (Mmatch.instantiate) *)
                  match Core_parse.label_of_token x0 with
                  | Some (_, `Value) -> ()
                  | Some (_, `Pun) when key -> ()
                  | lab ->
                  let x = match lab with Some ((ALabelled l | AOptional l), `Pun) -> l | _ -> x0 in
                  if List.mem_assoc x vars then (
                    let maxpd = List.fold_left (fun a (y, e) -> if y = x then max a e else a) 0 vars in
                    if d < maxpd && not (List.mem x !seen_depth) then (
                      seen_depth := x :: !seen_depth;
                      report "expand/ellipsis-depth"
                        (Printf.sprintf "`%s` is matched under %d ellipsis level(s) but used under %d" x maxpd d)))
                  else if (not key) && (not (skip_ident ~literals ~known_globals ~binders x)) && not (List.mem x !seen_unbound)
                  then (
                    seen_unbound := x :: !seen_unbound;
                    report "expand/unbound-template-id"
                      (Printf.sprintf "identifier `%s` in template of `%s` is not bound" x mname)))
              end
            in
            let clauses =
              List.filter_map
                (fun (c : Sexp.t) ->
                  match c.node with
                  | List (Paren, [ p; tm ]) -> (
                      let head_ok =
                        match p.node with
                        | List (Paren, hd :: _) -> Sexp.ident_name hd = Some "_"
                        | _ -> false
                      in
                      if not head_ok then (
                        bad ~at:p "clause pattern must be a () list whose head is `_`"; None)
                      else
                        match parse_pat ~literals p with
                        | Error (msg, at) -> bad ~at msg; None
                        | Ok pat ->
                            let cl = { pat; tmpl = tm; span = c.span } in
                            check_clause cl; Some cl)
                  | _ -> bad ~at:c "clause must be a two-element (pattern template) list"; None)
                clause_forms
            in
            Some
              { name = mname; usage = Option.value !usage ~default:"";
                literals; clauses; def_span = form.span; def_module = module_path; def_path = form.path })
    | _ -> bad "expected (defmacro name :usage \"(name ...)\" (pattern template)+)"; None
  in
  match (!diags, result) with
  | [], Some m -> Ok m
  | ds, _ -> Error (List.rev ds)
