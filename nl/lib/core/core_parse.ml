(* Sexp (after macro expansion) -> Core AST. Grammar: 02 §3. A form that does not parse yields
   diagnostics and no node; refutable `let` patterns are reported but the form is kept. *)
open Ast

exception Fail of Diag.t

let acc : Diag.t list ref = ref []

let fail_with code ?expected ?fixes (s : Sexp.t) msg =
  raise (Fail (Diag.make ~code ~span:s.span ~path:s.path ?expected ?fixes msg))

let hint title = { Diag.title; applicability = Hint; kind = None; cls = Local; edits = [] }

(* parse/bad-form at [s]: "malformed `form`: expected <shape>" *)
let bad form expected (s : Sexp.t) =
  fail_with "parse/bad-form" ~expected ~fixes:[ hint ("write it as " ^ expected) ] s
    (Printf.sprintf "malformed `%s`: expected %s" form expected)

(* a reason string at a gated site is never empty *)
let reason_msg = "a reason is required"

let reason_line_msg = "a reason is one line of at most 120 bytes"

let reason_problem (v : string) =
  if String.trim v = "" then Some reason_msg
  else if String.length v > 120 || String.contains v '\n' || String.contains v '\r' then Some reason_line_msg
  else None

let reason_refused expected (r : Sexp.t) msg =
  let fix = if msg = reason_msg then "say why in the string" else "say why in one line of at most 120 bytes" in
  fail_with "parse/bad-form" ~expected ~fixes:[ hint fix ] r msg

let is_cap n = n <> "" && n.[0] >= 'A' && n.[0] <= 'Z'
(* every ident remembers the path of the atom it came from, so duplicate-binder can point at it *)
let idpaths : (ident * int list) list ref = ref []

let id_of (s : Sexp.t) : ident option =
  match s.node with
  | Atom (Ident, n) ->
      let i = { name = n; mark = s.mark; loc = s.span; ipath = s.path } in
      idpaths := (i, s.path) :: !idpaths;
      Some i
  | _ -> None
let ident form expected s = match id_of s with Some i -> i | None -> bad form expected s
let is_ident n (s : Sexp.t) = match s.node with Atom (Ident, m) -> m = n | _ -> false
let head_of (s : Sexp.t) = match s.node with List (Paren, { node = Atom (Ident, h); _ } :: _) -> Some h | _ -> None

(* "M.N.x" -> (["M"; "N"], "x"); only names that start capitalised are split (so `+.` is intact) *)
let split_qual form expected (s : Sexp.t) n =
  if is_cap n && String.contains n '.' then
    let parts = String.split_on_char '.' n in
    if List.mem "" parts then bad form expected s
    else
      let rev = List.rev parts in
      let lead = List.rev (List.tl rev) in
      if List.for_all is_cap lead then (lead, List.hd rev) else bad form expected s
  else ([], n)

let str form expected (s : Sexp.t) =
  match s.node with
  | Atom (String, t) -> ( match Sexp.string_value t with Some v -> v | None -> bad form expected s)
  | _ -> bad form expected s

(* ---------- types ---------- *)

let builtin_tys = [ "int"; "float"; "string"; "char"; "bool"; "unit" ]
let ty_shape = "a type (02 §3.2)"

(* a labelled or optional parameter [(~x : T)] / [(?x : T)] belongs on a fn, lambda
   or letrec parameter or in an arrow type (at any depth); anywhere else it is refused at its name *)
let label_position_msg = "a labelled or optional parameter is allowed only on a `fn`, `lambda` or `letrec` parameter or in an arrow type"
let is_label n = String.length n > 1 && (n.[0] = '~' || n.[0] = '?')
let bad_label_position (x : Sexp.t) =
  fail_with "parse/bad-form" ~expected:"(x : type)" ~fixes:[ hint "write the parameter as (x : type)" ] x label_position_msg

(* the label [x] of [~x] is an OCaml label: a lowercase identifier that is not a keyword *)
let check_label (x : Sexp.t) n =
  let l = String.sub n 1 (String.length n - 1) in
  let ok =
    (match l.[0] with 'a' .. 'z' | '_' -> true | _ -> false)
    && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) l
    && not (List.mem l Mlname.reserved)
  in
  if not ok then
    fail_with "parse/bad-form" ~expected:"(~x : type)" ~fixes:[ hint "rename the label" ] x
      (Printf.sprintf "the label `%s` is not an OCaml label: write a lowercase identifier that is not an OCaml keyword" n)

(* a call-site label token: [~x:] / [?x:] take the next argument (`Value), bare
   [~x] / [?x] pun a variable (`Pun); the label is a lowercase identifier *)
let label_of_token n : (alabel * [ `Value | `Pun ]) option =
  let len = String.length n in
  if len < 2 || (n.[0] <> '~' && n.[0] <> '?') then None
  else
    let value = n.[len - 1] = ':' in
    let l = String.sub n 1 (len - 1 - if value then 1 else 0) in
    let ok =
      l <> ""
      && (match l.[0] with 'a' .. 'z' | '_' -> true | _ -> false)
      && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) l
    in
    if not ok then None
    else Some ((if n.[0] = '~' then ALabelled l else AOptional l), if value then `Value else `Pun)

let label_text = function ALabelled l -> "~" ^ l | AOptional l -> "?" ^ l

(* a label atom outside a call's argument list *)
let bad_label_atom (s : Sexp.t) =
  match s.node with
  | Atom (Ident, n) when label_of_token n <> None ->
      let l = match fst (Option.get (label_of_token n)) with ALabelled l | AOptional l -> l in
      fail_with "parse/bad-form" ~expected:"(f ~x:e)" ~fixes:[ hint "write the label inside the call: (f ~x:e)" ] s
        (Printf.sprintf "`~%s:` labels an argument; write it inside the call: (f ~%s:e)" l l)
  | _ -> ()

let duplicate_label (s : Sexp.t) l =
  fail_with "parse/bad-form" ~expected:"each label once" ~fixes:[ hint "give each label once" ] s
    (Printf.sprintf "label `%s` given twice" l)

(* labels are given once: the second occurrence is refused *)
let check_labels_once (items : (string option * Sexp.t) list) =
  ignore
    (List.fold_left
       (fun seen (l, (s : Sexp.t)) ->
         match l with
         | None -> seen
         | Some l ->
             let name = String.sub l 1 (String.length l - 1) in
             if List.mem name seen then duplicate_label s l else name :: seen)
       [] items)

let default_msg_named = "a default must be an atom: a literal, `[]`, a nullary constructor, `()` or a variable"
let default_msg_anon = "a default needs a named function; a `lambda` or `letrec` parameter has none"

let unit_param (p : Sexp.t) : ident * Ast.ty =
  ({ name = "()"; mark = None; loc = p.span; ipath = p.path }, TName ([], "unit", []))

let plabel_text = function PNone -> None | PLabelled x -> Some ("~" ^ x) | POptional (x, _) -> Some ("?" ^ x)

let rec ty (s : Sexp.t) : Ast.ty =
  match s.node with
  | Atom (Ident, n) ->
      if List.mem n builtin_tys then TName ([], n, [])
      else
        let p, last = split_qual "type" ty_shape s n in
        if p <> [] || is_cap last then TName (p, last, []) else TVar last
  | List (Paren, { node = Atom (Ident, "tuple"); _ } :: (_ :: _ :: _ as l)) -> TTuple (List.map ty l)
  | List (Paren, { node = Atom (Ident, "tuple"); _ } :: _) -> bad "tuple type" "(tuple type type+)" s
  | List (Paren, { node = Atom (Ident, "->"); _ } :: (_ :: _ :: _ as l)) ->
      let rev = List.rev l in
      let arg (a : Sexp.t) =
        match a.node with
        | List (Paren, [ x; c; t ]) when is_ident ":" c ->
            let n = (ident "->" "(-> argty+ type)" x).name in
            if is_label n then check_label x n;
            (Some n, ty t)
        | _ -> (None, ty a)
      in
      TArrow (List.map arg (List.rev (List.tl rev)), ty (List.hd rev))
  | List (Paren, { node = Atom (Ident, "->"); _ } :: _) -> bad "->" "(-> argty+ type)" s
  | List (Paren, [ { node = Atom (Ident, "sendable"); _ }; t ]) -> TSendable (ty t)
  | List (Paren, { node = Atom (Ident, "sendable"); _ } :: _) -> bad "sendable" "(sendable type)" s
  | List (Paren, [ { node = Atom (Ident, "result"); _ }; t; e ]) -> TResult (ty t, errrow e)
  | List (Paren, { node = Atom (Ident, "result"); _ } :: _) -> bad "result" "(result type errrow)" s
  | List (Paren, { node = Atom (Ident, ("iarray" | "ref" | "array" | "atomic" | "mutex" | "domain_local" as h)); _ } :: args) ->
      if List.length args <> 1 then bad h (Printf.sprintf "(%s type)" h) s
      else TName ([], h, List.map ty args)
  | List (Paren, ({ node = Atom (Ident, n); _ } as h) :: (_ :: _ as args)) ->
      let p, last = split_qual "type" "(name type+)" h n in
      TName (p, last, List.map ty args)
  | List (Brace, [ x; c; t; bar; pred ]) when is_ident ":" c && is_ident "|" bar ->
      TRefine ((ident "refinement" "{x : type | pred}" x).name, ty t, pred)
  | List (Brace, _) -> bad "refinement" "{x : type | pred}" s
  | _ -> bad "type" ty_shape s

and errrow (s : Sexp.t) : errrow =
  match s.node with
  | List (Paren, { node = Atom (Ident, "|"); _ } :: (_ :: _ as entries)) ->
      let shape = "(| ErrCtor+) where ErrCtor is C or (C type+)" in
      let entry (e : Sexp.t) =
        match e.node with
        | Atom (Ident, c) when is_cap c -> (c, [])
        | List (Paren, ({ node = Atom (Ident, c); _ }) :: (_ :: _ as ts)) when is_cap c -> (c, List.map ty ts)
        | _ -> bad "error row" shape e
      in
      Row (List.map entry entries)
  | List (Paren, { node = Atom (Ident, "|"); _ } :: _) -> bad "error row" "(| ErrCtor+)" s
  | _ -> RowType (ty s)

(* ---------- patterns ---------- *)

let pat_shape = "a pattern (02 §3.4)"

let lit_of_atom (s : Sexp.t) k t form : lit =
  match k with
  | Sexp.Int -> ( match Sexp.int_value t with Some v -> LInt v | None -> bad form "an integer literal" s)
  | Float -> LFloat t
  | String -> ( match Sexp.string_value t with Some v -> LString v | None -> bad form "a string literal" s)
  | Char -> ( match Sexp.char_value t with Some v -> LChar v | None -> bad form "a char literal" s)
  | Bool -> LBool (t = "true")
  | Ident -> bad form "a literal" s

let rec pat_raw (s : Sexp.t) : Ast.pat =
  match s.node with
  | Atom (Ident, "_") -> PWild
  | Atom (Ident, ("true" | "false" as b)) -> PLit (LBool (b = "true"))
  | Atom (Ident, n) ->
      bad_label_atom s;
      let p, last = split_qual "pattern" pat_shape s n in
      if is_cap last then PCtor (p, last, [])
      else if p <> [] then bad "pattern" pat_shape s
      else PVar (ident "pattern" pat_shape s)
  | Atom (k, t) -> PLit (lit_of_atom s k t "pattern")
  | List (Paren, []) -> PLit LUnit
  | List (Square, l) -> PList (List.map pat_raw l)
  | List (Brace, l) when l <> [] ->
      (* a qualified label [M.f] binds [f] *)
      PRecord (List.map (fun s -> let (i : ident) = ident "record pattern" "{f:ident+}" s in (i.name, { i with name = snd (Ast.split_label i.name) })) l)
  | List (Paren, ({ node = Atom (Ident, h); _ } as hd) :: args) -> (
      match (h, args) with
      | "::", [ a; b ] -> PCons (pat_raw a, pat_raw b)
      | "::", _ -> bad "::" "(:: pattern pattern)" s
      | "tuple", _ :: _ :: _ -> PTuple (List.map pat_raw args)
      | "tuple", _ -> bad "tuple" "(tuple pattern pattern+)" s
      | "as", [ p; x ] -> PAs (pat_raw p, ident "as" "(as pattern x:ident)" x)
      | "as", _ -> bad "as" "(as pattern x:ident)" s
      | "or", _ :: _ :: _ -> POr (List.map pat_raw args)
      | "or", _ -> bad "or" "(or pattern pattern+)" s
      | ":", [ p; t ] -> PAnnot (pat_raw p, ty t)
      | ":", _ -> bad ":" "(: pattern type)" s
      | _ ->
          let p, last = split_qual "pattern" "(Ctor pattern+)" hd h in
          if is_cap last && args <> [] then PCtor (p, last, List.map pat_raw args)
          else bad "pattern" "(Ctor pattern+)" s)
  | _ -> bad "pattern" pat_shape s

(* Variables bound by [p]. A name twice in one alternative is parse/duplicate-binder at the
   second occurrence; `or` alternatives are each checked, and bind the first one's names. *)
let add_binder ?(what = "pattern") seen (i : ident) =
  if List.exists (fun (j : ident) -> j.name = i.name && j.mark = i.mark) seen then
    let path = Option.value (List.assq_opt i !idpaths) ~default:[] in
    raise
      (Fail
         (Diag.make ~code:"parse/duplicate-binder" ~span:i.loc ~path
            ~fixes:[ hint (Printf.sprintf "rename one of the two `%s` binders" i.name) ]
            (Printf.sprintf "`%s` is bound twice in this %s" i.name what)))
  else seen @ [ i ]

let rec binders (p : Ast.pat) : ident list =
  let add = add_binder in
  let many ps = List.fold_left (fun seen p -> List.fold_left add seen (binders p)) [] ps in
  match p with
  | PWild | PLit _ -> []
  | PVar i -> [ i ]
  | PCtor (_, _, ps) | PList ps | PTuple ps -> many ps
  | PCons (a, b) -> many [ a; b ]
  | PRecord is -> List.fold_left add [] (List.map snd is)
  | PAs (q, i) -> List.fold_left add [] (binders q @ [ i ])
  | POr alts -> ( match List.map binders alts with first :: _ -> first | [] -> [])
  | PAnnot (q, _) -> binders q

let pat_checked (s : Sexp.t) : Ast.pat =
  let p = pat_raw s in
  ignore (binders p);
  p

let rec irrefutable = function
  | PWild | PVar _ | PRecord _ | PLit LUnit -> true
  | PTuple ps -> List.for_all irrefutable ps
  | PAnnot (p, _) | PAs (p, _) -> irrefutable p
  | _ -> false

(* ---------- expressions ---------- *)

let mk (s : Sexp.t) e : expr = { e; loc = s.span; path = s.path }
let top_only =
  [ "fn"; "val"; "type"; "module"; "functor"; "sig"; "open"; "require"; "import"; "defmacro"; "splice";
    "test"; "test-io"; "property"; "measure"; "qualifier"; "pred"; "invariant"; "lemma"; "example" ]

(* the parameter named by [~x] / [?x] is [x]; a [_]-prefixed [~_x] / [?_x] has the label [x] and the
   binder [_x] (an unused labelled parameter, warning-27-free) *)
let label_param (x : Sexp.t) (i : ident) =
  let sigil = i.name.[0] in
  let text = String.sub i.name 1 (String.length i.name - 1) in
  if text = "_" then
    fail_with "parse/bad-form" ~expected:"(~_x : type)" ~fixes:[ hint "write a name after `_`, as in `~_x`" ] x
      "a labelled parameter needs a name after `_`";
  let l = if text.[0] = '_' then String.sub text 1 (String.length text - 1) else text in
  check_label x (String.make 1 sigil ^ l);
  let optional = sigil = '?' in
  let i = { i with name = text } in
  idpaths := (i, x.path) :: !idpaths;
  (i, l, optional)

(* a lambda/letrec parameter: [x], [(x : T)], [~x], [(~x : T)], [?x], [(?x : T)], or [()] *)
let lparam (p : Sexp.t) : (ident * Ast.ty option) * plabel =
  let shape = "x or (x : type)" in
  let labelled (x : Sexp.t) ty_ =
    let i = ident "parameter" shape x in
    if is_label i.name then
      let i, l, optional = label_param x i in
      ((i, ty_), if optional then POptional (l, None) else PLabelled l)
    else ((i, ty_), PNone)
  in
  match p.node with
  | Atom (Ident, _) -> labelled p None
  | List (Paren, []) ->
      let i, t = unit_param p in
      ((i, Some t), PNone)
  | List (Paren, [ x; c; t ]) when is_ident ":" c -> labelled x (Some (ty t))
  | List (Paren, [ x; c; _; eq; _ ]) when is_ident ":" c && is_ident "=" eq && (match x.node with Atom (Ident, n) -> is_label n && n.[0] = '?' | _ -> false) ->
      fail_with "parse/bad-form" ~expected:shape ~fixes:[ hint "drop the default, or make this a named `fn`" ] p default_msg_anon
  | _ -> bad "parameter" shape p

let lparams form shape (s : Sexp.t) =
  match s.node with
  | List (Paren, l) ->
      let ps = List.map lparam l in
      check_labels_once (List.map2 (fun (_, pl) (sx : Sexp.t) -> (plabel_text pl, sx)) ps l);
      ignore (List.fold_left (fun seen ((i : ident), _) -> if i.name = "()" then seen else add_binder seen i) [] (List.map fst ps));
      (List.map fst ps, List.map snd ps)
  | _ -> bad form shape s

let rec expr_raw (s : Sexp.t) : expr =
  match s.node with
  | Atom (Ident, ("true" | "false" as b)) -> mk s (ELit (LBool (b = "true")))
  | Atom (Ident, n) ->
      bad_label_atom s;
      let p, last = split_qual "name" "an identifier or Module.name" s n in
      if is_cap last then mk s (ECtor (p, last, []))
      else mk s (EVar (p, { name = last; mark = s.mark; loc = s.span; ipath = s.path }))
  | Atom (k, t) -> mk s (ELit (lit_of_atom s k t "literal"))
  | List (Paren, []) -> mk s (ELit LUnit)
  | List (Square, l) -> mk s (EList (List.map expr_raw l))
  | List (Brace, l) -> record s l
  | List (Paren, h :: args) -> (
      let sh form shape = bad form shape s in
      match h.node with
      | Atom (Ident, n) -> (
          match (n, args) with
          (* the quantifier sugar of predicates, by shape: a binder list [((x : T))] first.
             [(%forall (lambda ((x : T)) p) l)]: Infer types it only in a predicate; the binder is in
             scope in the body only *)
          | ("forall" | "exists" | "sum"), [ ({ node = List (Paren, [ { node = List (Paren, [ x; c; t ]); _ } ]); _ } as b); l; body ]
            when is_ident ":" c ->
              let id = ident n (Printf.sprintf "(%s ((x : type)) list body)" n) x in
              let q = mk h (EVar ([], { name = "%" ^ n; mark = None; loc = h.span; ipath = h.path })) in
              mk s (EApp (q, [ mk b (ELambda ([ (id, Some (ty t)) ], [ PNone ], expr_raw body)); expr_raw l ]))
          | "if", [ c; a; b ] -> mk s (EIf (expr_raw c, expr_raw a, expr_raw b))
          | "if", _ -> sh "if" "(if cond then else)"
          | "match", e :: (_ :: _ as cls) -> mk s (EMatch (expr_raw e, List.map clause cls))
          | "match", _ -> sh "match" "(match expr clause+)"
          | ("let" | "let?"), [ bs; body ] ->
              let binds = bindings n bs in
              let body = expr_raw body in
              mk s (if n = "let" then ELet (binds, body) else ELetQ (binds, body))
          | ("let" | "let?"), _ -> sh n (Printf.sprintf "(%s (bind+) expr)" n)
          | "letrec", [ { node = List (Paren, fs); _ }; body ] when fs <> [] ->
              let shape = "(letrec ((f:ident (lparam*) expr)+) expr)" in
              let one (f : Sexp.t) =
                match f.node with
                | List (Paren, [ name; ps; b ]) ->
                    let ps, pls = lparams "letrec" shape ps in
                    (ident "letrec" shape name, ps, pls, expr_raw b)
                | _ -> bad "letrec" shape f
              in
              let fs = List.map one fs in
              ignore (List.fold_left (fun seen (i, _, _, _) -> add_binder ~what:"letrec" seen i) [] fs);
              mk s (ELetrec (fs, expr_raw body))
          | "letrec", _ -> sh "letrec" "(letrec ((f:ident (lparam*) expr)+) expr)"
          | "lambda", [ ps; body ] ->
              let ps, pls = lparams "lambda" "(lambda (lparam*) expr)" ps in
              mk s (ELambda (ps, pls, expr_raw body))
          | "lambda", _ -> sh "lambda" "(lambda (lparam*) expr)"
          | "do", _ :: _ -> mk s (EDo (List.map expr_raw args))
          | "do", _ -> sh "do" "(do expr+)"
          | "tuple", _ :: _ :: _ -> mk s (ETuple (List.map expr_raw args))
          | "tuple", _ -> sh "tuple" "(tuple expr expr+)"
          | ".", [ e; f ] -> mk s (EField (expr_raw e, ident "." "(. expr f:ident)" f))
          | ".", _ -> sh "." "(. expr f:ident)"
          | ":", [ e; t ] -> mk s (EAnnot (expr_raw e, ty t))
          | ":", _ -> sh ":" "(: expr type)"
          | "set!", [ a; b ] -> mk s (ESet (expr_raw a, expr_raw b))
          | "set!", _ -> sh "set!" "(set! expr expr)"
          | "deref", [ e ] -> mk s (EDeref (expr_raw e))
          | "deref", _ -> sh "deref" "(deref expr)"
          | "ref", [ e ] -> mk s (ERef (expr_raw e))
          | "ref", _ -> sh "ref" "(ref expr)"
          | "assert", [ p ] -> mk s (EAssert p)
          | "assert", _ -> sh "assert" "(assert pred)"
          | "assume", [ p ] -> mk s (EAssume p)
          | "assume", _ -> sh "assume" "(assume pred)"
          | "unreachable", [] -> mk s EUnreachable
          | "unreachable", _ -> sh "unreachable" "(unreachable)"
          | "todo", [ m ] -> mk s (ETodo (str "todo" "(todo \"msg\")" m))
          | "todo", _ -> sh "todo" "(todo \"msg\")"
          | "unsafe_sendable", [ e; r ] ->
              let reason =
                match r.node with
                | Atom (String, t) when (match Sexp.string_value t with Some v -> String.trim v <> "" | None -> false) ->
                    let v = Option.get (Sexp.string_value t) in
                    (match reason_problem v with
                     | Some msg -> reason_refused "(unsafe_sendable expr \"reason\")" r msg
                     | None -> v)
                | _ ->
                    fail_with "send/unsafe-reason" ~expected:"(unsafe_sendable expr \"reason\")"
                      ~fixes:[ hint "give the reason as a non-empty string literal" ] r
                      "the reason of unsafe_sendable must be a non-empty string literal"
              in
              mk s (EUnsafeSendable (expr_raw e, reason))
          | "unsafe_sendable", _ -> sh "unsafe_sendable" "(unsafe_sendable expr \"reason\")"
          | "parallel", pool :: (_ :: _ :: _ as rest) ->
              let rev = List.rev rest in
              let shape = "(parallel pool (x:ident expr)+ body)" in
              let bind (b : Sexp.t) =
                match b.node with
                | List (Paren, [ x; e ]) -> (ident "parallel" shape x, expr_raw e)
                | _ -> bad "parallel" shape b
              in
              let binds = List.map bind (List.rev (List.tl rev)) in
              (* a branch name twice is parse/duplicate-binder at its second occurrence *)
              ignore (List.fold_left (fun seen (i, _) -> add_binder ~what:"parallel form" seen i) [] binds);
              mk s (EParallel (expr_raw pool, binds, expr_raw (List.hd rev)))
          | "parallel", _ -> sh "parallel" "(parallel pool (x:ident expr)+ body)"
          | _ when List.mem n top_only ->
              bad n "an expression (this form is only allowed at top level)" s
          | _ ->
              if args = [] then sh "application" "(f expr+)"
              else
                let p, last = split_qual "name" "an identifier or Module.name" h n in
                if is_cap last then mk s (ECtor (p, last, List.map expr_raw args))
                else mk s (EApp (expr_raw h, call_args args)))
      | _ -> if args = [] then bad "application" "(f expr+)" s else mk s (EApp (expr_raw h, call_args args)))

(* a call's arguments: [~x:e] / [?x:e] label the next expression, bare [~x] / [?x]
   pun the variable [x]; each label once *)
and call_args (args : Sexp.t list) : expr list =
  let rec go = function
    | [] -> []
    | (a : Sexp.t) :: rest -> (
        match a.node with
        | Atom (Ident, n) -> (
            match label_of_token n with
            | Some (l, `Value) -> (
                match rest with
                | v :: rest' when (match v.node with Atom (Ident, m) -> label_of_token m = None | _ -> true) ->
                    (mk a (ELabel (l, expr_raw v)), a) :: go rest'
                | _ ->
                    let t = label_text l in
                    fail_with "parse/bad-form" ~expected:"(f ~x:e)" ~fixes:[ hint "give the label its argument: (f ~x:e)" ] a
                      (Printf.sprintf "`%s:` needs an argument" t))
            | Some (l, `Pun) ->
                let x = String.sub n 1 (String.length n - 1) in
                let v = mk a (EVar ([], { name = x; mark = a.mark; loc = a.span; ipath = a.path })) in
                (mk a (ELabel (l, v)), a) :: go rest
            | None -> (expr_raw a, a) :: go rest)
        | _ -> (expr_raw a, a) :: go rest)
  in
  let es = go args in
  check_labels_once (List.map (fun ((e : expr), a) -> ((match e.e with ELabel (l, _) -> Some (label_text l) | _ -> None), a)) es);
  List.map fst es

and record s l =
  let shape = "{f:ident expr ...} or {r:expr with f:ident expr ...}" in
  let rec pairs = function
    | [] -> []
    | k :: v :: rest -> (ident "record" shape k, expr_raw v) :: pairs rest
    | [ x ] -> bad "record" shape x
  in
  match l with
  | [ _; w ] when is_ident "with" w -> bad "record update" shape s
  | r :: w :: (_ :: _ as rest) when is_ident "with" w ->
      if List.length rest mod 2 <> 0 then bad "record update" shape s
      else mk s (EUpdate (expr_raw r, pairs rest))
  | _ :: _ -> if List.length l mod 2 <> 0 then bad "record" shape s else mk s (ERecord (pairs l))
  | [] -> bad "record" shape s

and clause (c : Sexp.t) : clause =
  let shape = "(pattern expr) or (pattern (when expr) expr)" in
  match c.node with
  | List (Paren, [ p; b ]) -> let cpat = pat_checked p in { cpat; guard = None; body = expr_raw b; cloc = c.span; cpath = c.path }
  | List (Paren, [ p; { node = List (Paren, [ w; g ]); _ }; b ]) when is_ident "when" w ->
      let cpat = pat_checked p in
      { cpat; guard = Some (expr_raw g); body = expr_raw b; cloc = c.span; cpath = c.path }
  | _ -> bad "match clause" shape c

and bindings form (bs : Sexp.t) : (Ast.pat * expr) list =
  let shape = Printf.sprintf "(%s ((x expr) | (pattern expr))+ body)" form in
  match bs.node with
  | List (Paren, (_ :: _ as l)) ->
      List.map
        (fun (b : Sexp.t) ->
          match b.node with
          | List (Paren, [ p; e ]) ->
              let pt = pat_checked p in
              if not (irrefutable pt) then
                acc :=
                  !acc
                  @ [ Diag.make ~code:"total/refutable-let" ~span:p.span ~path:p.path
                        ~fixes:[ hint (Printf.sprintf "bind with (match e (%s body) (_ ...)) instead of `%s`" (Sexp.to_string p) form) ]
                        (Printf.sprintf "`%s` pattern may fail to match; use `match`" form) ];
              (pt, expr_raw e)
          | _ -> bad form shape b)
        l
  | _ -> bad form shape bs

(* ---------- top-level forms ---------- *)

let always_true_msg = "an example must be able to fail: its result is always true"

let rec always_is (b : bool) (s : Sexp.t) =
  let last l = List.nth l (List.length l - 1) in
  match s.node with
  | Atom (Bool, v) -> v = string_of_bool b
  | List (Paren, h :: args) -> (
      match (Sexp.ident_name h, args) with
      | Some ("let" | "letrec"), [ _; body ] -> always_is b body
      | Some "if", [ _; x; y ] -> always_is b x && always_is b y
      | Some "match", _ :: (_ :: _ as cls) ->
          List.for_all (fun (c : Sexp.t) -> match c.node with List (Paren, (_ :: _ :: _ as parts)) -> always_is b (last parts) | _ -> false) cls
      | Some "do", (_ :: _ as es) -> always_is b (last es)
      | Some ":", [ e; _ ] -> always_is b e
      | Some "not", [ e ] -> always_is (not b) e
      | Some "and", (_ :: _ as es) -> if b then List.for_all (always_is true) es else List.exists (always_is false) es
      | Some "or", (_ :: _ as es) -> if b then List.exists (always_is true) es else List.for_all (always_is false) es
      | _ -> false)
  | _ -> false

let always_true = always_is true

let is_lint_allow (a : Sexp.t) = head_of a = Some "lint-allow"

let reason form expected (r : Sexp.t) =
  let v = str form expected r in
  match reason_problem v with Some msg -> reason_refused expected r msg | None -> v

let lint_allow (a : Sexp.t) : string * string =
  match a.node with
  | List (Paren, [ _; { node = Atom (Ident, n); _ }; r ]) -> (n, reason "lint-allow" "(lint-allow NAME \"reason\")" r)
  | _ -> bad "lint-allow" "(lint-allow NAME \"reason\")" a

(* (sql-unchecked KIND "reason") on a top-level val; KIND access or shape, else
   sql/unchecked-reason; the reason as lint-allow's (parse/bad-form) *)
let is_sql_unchecked (a : Sexp.t) = head_of a = Some "sql-unchecked"

let sql_unchecked_shape = "(sql-unchecked access|shape \"reason\")"

let sql_unchecked (a : Sexp.t) : string * string =
  match a.node with
  | List (Paren, [ _; { node = Atom (Ident, (("access" | "shape") as k)); _ }; r ]) -> (k, reason "sql-unchecked" sql_unchecked_shape r)
  | List (Paren, [ _; ({ node = Atom (Ident, k); _ } as ka); _ ]) ->
      fail_with "sql/unchecked-reason" ~expected:sql_unchecked_shape ~fixes:[ hint "write access or shape" ] ka
        (Printf.sprintf "`%s` is no sql-unchecked kind: access or shape" k)
  | _ -> fail_with "sql/unchecked-reason" ~expected:sql_unchecked_shape ~fixes:[ hint ("write " ^ sql_unchecked_shape) ] a "malformed `sql-unchecked`"

let affine_shape = "(affine tyvar+)"
let borrow_shape = "(borrow param+)"

(* [(affine a b)] / [(borrow x y)], each naming at least one lowercase identifier *)
let names_attr form shape (a : Sexp.t) =
  match a.node with
  | List (Paren, _ :: (_ :: _ as ns)) ->
      List.map
        (fun (n : Sexp.t) ->
          match n.node with
          | Atom (Ident, x) when x <> "" && (match x.[0] with 'a' .. 'z' | '_' -> true | _ -> false) && not (String.contains x '.') -> x
          | _ -> bad form shape n)
        ns
  | _ -> bad form shape a

let attr (a : Sexp.t) : attr =
  match a.node with
  | List (Paren, [ { node = Atom (Ident, "partial"); _ }; r ]) -> Partial (reason "partial" "(partial \"reason\")" r)
  | List (Paren, [ { node = Atom (Ident, "decreases"); _ }; e ]) -> Decreases e
  | List (Paren, [ { node = Atom (Ident, "requires"); _ }; e ]) -> Requires e
  | List (Paren, [ { node = Atom (Ident, "ensures"); _ }; e ]) -> Ensures e
  | List (Paren, [ { node = Atom (Ident, "budget"); _ }; { node = Atom (Int, t); _ } ]) when Sexp.int_value t <> None ->
      Budget (Option.get (Sexp.int_value t))
  | _ when is_lint_allow a -> let n, r = lint_allow a in Lint_allow (n, r)
  | List (Paren, { node = Atom (Ident, "affine"); _ } :: _) -> Affine (names_attr "affine" affine_shape a)
  | List (Paren, { node = Atom (Ident, "borrow"); _ } :: _) -> Borrow (names_attr "borrow" borrow_shape a)
  | _ ->
      bad "fn attribute"
        "(partial \"reason\") | (decreases expr) | (requires pred) | (ensures pred) | (budget int) | (lint-allow NAME \"reason\") | (affine tyvar+) | (borrow param+)" a

let fn_shape = "(fn name ((x : type) ...) : type attr* body)"

let param (p : Sexp.t) =
  match p.node with
  | List (Paren, [ x; c; t ]) when is_ident ":" c ->
      let i = ident "fn" fn_shape x in
      if is_label i.name then bad_label_position x;
      (i, ty t)
  | _ -> bad "fn parameter" "(x : type)" p

(* a fn's parameter: [(x : T)], [(~x : T)] labelled, [(?x : T)] optional, [(?x : T = atom)] optional
   with a default, or [()] (the anonymous unit parameter); a labelled one is named [x] *)
let fn_param (p : Sexp.t) : (ident * Ast.ty) * plabel =
  let labelled (x : Sexp.t) t default =
    let i = ident "fn" fn_shape x in
    if is_label i.name then (
      let i, l, optional = label_param x i in
      ((i, ty t), if optional then POptional (l, default) else PLabelled l))
    else ((i, ty t), PNone)
  in
  match p.node with
  | List (Paren, []) -> (unit_param p, PNone)
  | List (Paren, [ x; c; t ]) when is_ident ":" c -> labelled x t None
  | List (Paren, [ x; c; t; eq; d ]) when is_ident ":" c && is_ident "=" eq && (match x.node with Atom (Ident, n) -> is_label n && n.[0] = '?' | _ -> false) ->
      let de = expr_raw d in
      (match de.e with
       | ELit _ | ECtor (_, _, []) | EVar _ | EList [] -> ()
       | _ -> fail_with "parse/bad-form" ~expected:"(?x : T = atom)" ~fixes:[ hint "write the default as an atom" ] d default_msg_named);
      labelled x t (Some de)
  | _ -> bad "fn parameter" "(x : type)" p

(* a fn's parameter list: the binders are distinct (the anonymous [()] is never bound), the labels once *)
let fn_params (ps : Sexp.t) =
  match ps.node with
  | List (Paren, l) ->
      let params, labels = List.split (List.map fn_param l) in
      check_labels_once (List.map2 (fun pl (sx : Sexp.t) -> (plabel_text pl, sx)) labels l);
      ignore (List.fold_left (fun seen ((i : ident), _) -> if i.name = "()" then seen else add_binder seen i) [] params);
      (params, labels)
  | _ -> bad "fn" fn_shape ps

(* ---------- lemma ---------- *)

let lemma_shape = "(lemma name ((x : type) ...) (requires pred)* (ensures pred)+ body)"
let lemma_sig_shape = "(lemma name ((x : type) ...) (requires pred)* (ensures pred)+)"
let is_contract_form (s : Sexp.t) = match head_of s with Some ("requires" | "ensures" | "decreases" | "partial" | "budget" | "lint-allow") -> true | _ -> false

let lemma_params form shape (ps : Sexp.t) =
  let params = match ps.node with List (Paren, l) -> List.map param l | _ -> bad form shape ps in
  (* a call is an application, so a parameterless fact belongs in an (assert ..) *)
  if params = [] then fail_with "parse/bad-form" ~expected:shape ps "a lemma needs at least one parameter";
  ignore (List.fold_left (fun seen (i, _) -> add_binder seen i) [] params);
  params

let conj_sexp (ps : Sexp.t list) : Sexp.t =
  match ps with
  | [ p ] -> p
  | p :: _ ->
      { p with node = List (Paren, { p with node = Atom (Ident, "and"); origin = None } :: ps); origin = None }
  | [] -> invalid_arg "conj_sexp"

(* A bodiless lemma's type (a sig or .nli item): the dependent arrow over its parameters, the
   requires a refinement of the last one, the ensures one of the unit result. *)
let lemma_arrow (whole : Sexp.t) (params : (ident * Ast.ty) list) (attrs : Sexp.t list) : Ast.ty =
  let pick k = List.filter_map (fun (a : Sexp.t) -> match a.node with List (Paren, [ h; p ]) when is_ident k h -> Some p | _ -> None) attrs in
  List.iter
    (fun (a : Sexp.t) ->
      match head_of a with
      | Some ("requires" | "ensures") -> ()
      | _ -> bad "lemma" lemma_sig_shape a)
    attrs;
  let rs = pick "requires" and es = pick "ensures" in
  if es = [] then bad "lemma" lemma_sig_shape whole;
  let n = List.length params in
  let ps =
    List.mapi
      (fun i ((x : ident), t) -> (Some x.name, if i = n - 1 && rs <> [] then Ast.TRefine (x.name, t, conj_sexp rs) else t))
      params
  in
  Ast.TArrow (ps, Ast.TRefine ("result", Ast.TName ([], "unit", []), conj_sexp es))

(* [once] is the type attribute atom after a head, so no type or type variable of a
   head takes that name *)
let reserved_once (s : Sexp.t) =
  fail_with "parse/reserved" ~expected:"name or (name tyvar+)"
    ~fixes:[ hint "rename it; `once` marks an affine type: (type (t a) once tydef)" ] s
    "`once` is reserved in a type head: it marks an affine type, (type t once tydef)"

let tyhead form (h : Sexp.t) : ident * string list =
  let shape = "name or (name tyvar+)" in
  let name (s : Sexp.t) = if is_ident "once" s then reserved_once s else ident form shape s in
  match h.node with
  | Atom (Ident, _) -> (name h, [])
  | List (Paren, n :: (_ :: _ as ps)) -> (name n, List.map (fun p -> (name p).name) ps)
  | _ -> bad form shape h

let field (f : Sexp.t) : field =
  let shape = "(f : type fattr*) or (mutable f : type fattr*), an fattr being a deriver attribute or (lint-allow NAME \"reason\")" in
  let build fm x c t rest =
    if not (is_ident ":" c) then bad "field" shape f;
    List.iter (fun a -> if is_lint_allow a then ignore (lint_allow a)) rest;
    { fname = ident "field" shape x; fty = ty t; fmutable = fm; fattrs = rest }
  in
  match f.node with
  | List (Paren, m :: x :: c :: t :: rest) when is_ident "mutable" m -> build true x c t rest
  | List (Paren, x :: c :: t :: rest) -> build false x c t rest
  | _ -> bad "field" shape f

(* Inline record constructors: [(Ctor (record field+))], the record its
   only payload, each field plain (no [mutable], no refinement anywhere in its type). *)
let inline_shape = "(Ctor (record (f : type)+))"
let inline_only_msg = "an inline record is a constructor's only payload"
let inline_plain_msg = "an inline record field is a plain field: no `mutable`, no refinement"
let inline_gadt_msg = "an inline record is not allowed in a `gadt` constructor"
let is_record_form (s : Sexp.t) = head_of s = Some "record"

let rec has_refine (t : Ast.ty) =
  match t with
  | TRefine _ -> true
  | TVar _ -> false
  | TName (_, _, a) | TTuple a -> List.exists has_refine a
  | TArrow (a, r) -> List.exists (fun (_, t) -> has_refine t) a || has_refine r
  | TSendable b -> has_refine b
  | TResult (t, RowType e) -> has_refine t || has_refine e
  | TResult (t, Row r) -> has_refine t || List.exists (fun (_, ts) -> List.exists has_refine ts) r

let inline_record (r : Sexp.t) : field list =
  match r.node with
  | List (Paren, _ :: (_ :: _ as fs)) ->
      List.map
        (fun (fx : Sexp.t) ->
          let f = field fx in
          if f.fmutable || has_refine f.fty then
            fail_with "parse/bad-form" ~expected:inline_shape
              ~fixes:[ hint "drop `mutable` and the refinement; refine where the value is used" ] fx inline_plain_msg;
          f)
        fs
  | _ -> bad "record" "(record field+)" r

(* a constructor form may end with [(key "wire")], the tag the derivers use; it is
   syntax only (no AST field: the derivers read the sexp), dropped here *)
let is_key_form (s : Sexp.t) = head_of s = Some "key"
let head_of_name (s : Sexp.t) = match s.node with Atom (Ident, n) -> Some n | _ -> None

let key_refusal_msg =
  "(key ..) is a wire tag: only a variant deriving yojson/sexp/of-req-json/to-req-json/route-params/sql-conflict uses it"

(* [keys_ok]: the variant derives a codec (yojson, sexp, of-req-json, to-req-json, route-params) or sql-conflict (where the key is
   the constraint name); elsewhere a key is refused *)
let strip_key ~keys_ok (c : Sexp.t) : Sexp.t =
  let refuse ?(fix = "drop the (key ..), or derive yojson, sexp, of-req-json, to-req-json, route-params or sql-conflict") (k : Sexp.t) msg =
    fail_with "parse/bad-form" ~expected:"(Ctor type* (key \"wire\"))" ~fixes:[ hint fix ] k msg
  in
  match c.node with
  | List (Paren, (n :: (_ :: _ as rest))) -> (
      match List.rev rest with
      | k :: before when is_key_form k ->
          (match k.node with
          | List (Paren, [ _; { node = Atom (String, t); _ } ]) -> (
              match Sexp.string_value t with
              | None -> bad "key" "(key \"wire\")" k
              | Some "" -> refuse ~fix:"give the key a non-empty wire tag" k "(key \"\") is empty: a wire tag is a non-empty string"
              | Some _ -> ())
          | _ -> bad "key" "(key \"wire\")" k);
          let is_unknown =
            head_of_name n = Some "Unknown"
            && (match before with [ { node = Atom (Ident, ("string" | "Req.text")); _ } ] -> true | _ -> false)
          in
          if is_unknown then refuse ~fix:"drop the (key ..): the Unknown arm decodes any other tag" k "the Unknown arm carries the wire tag itself"
          else if not keys_ok then refuse k key_refusal_msg;
          if before = [] then n else { c with node = List (Paren, n :: List.rev before) }
      | _ -> c)
  | _ -> c

(* a constructor, with its inline record fields when that is its payload *)
let ctor ~keys_ok (c : Sexp.t) : (string * Ast.ty list) * field list option =
  let shape = "Ctor or (Ctor type+) or " ^ inline_shape in
  let c = strip_key ~keys_ok c in
  match c.node with
  | Atom (Ident, n) when is_cap n -> ((n, []), None)
  | List (Paren, [ { node = Atom (Ident, n); _ }; r ]) when is_cap n && is_record_form r ->
      let fs = inline_record r in
      ((n, List.map (fun (f : field) -> f.fty) fs), Some fs)
  | List (Paren, { node = Atom (Ident, n); _ } :: (_ :: _ as ts)) when is_cap n -> (
      match List.find_opt is_record_form ts with
      | Some r ->
          fail_with "parse/bad-form" ~expected:inline_shape
            ~fixes:[ hint (Printf.sprintf "make the record %s's only payload, moving the other arguments into its fields" n) ]
            r inline_only_msg
      | None -> ((n, List.map ty ts), None))
  | _ -> bad "constructor" shape c

let gctor (g : Sexp.t) : gctor =
  let shape = "(Ctor ((x : type)*) type)" in
  match g.node with
  | List (Paren, [ { node = Atom (Ident, n); _ } as c; { node = List (Paren, ps); _ }; r ]) when is_cap n ->
      List.iter
        (fun (p : Sexp.t) ->
          match p.node with
          | List (Paren, [ _; _; t ]) when is_record_form t ->
              fail_with "parse/bad-form" ~expected:shape ~fixes:[ hint "declare a record type and take it as the argument" ] t
                inline_gadt_msg
          | _ -> ())
        ps;
      let gargs = List.map param ps in
      ignore (List.fold_left (fun seen (i, _) -> add_binder ~what:"constructor" seen i) [] gargs);
      { gname = ident "constructor" shape c; gargs; gresult = ty r; gloc = g.span; gpath = g.path }
  | _ -> bad "constructor" shape g

let tydef ?(keys_ok = false) (d : Sexp.t) : tydef =
  match d.node with
  | List (Paren, { node = Atom (Ident, "|"); _ } :: (_ :: _ as cs)) ->
      let cs = List.map (ctor ~keys_ok) cs in
      Variant (List.map fst cs, List.filter_map (fun ((n, _), fs) -> Option.map (fun fs -> (n, fs)) fs) cs)
  | List (Paren, { node = Atom (Ident, "|"); _ } :: _) -> bad "type" "(| ctor+)" d
  | List (Paren, { node = Atom (Ident, "record"); _ } :: (_ :: _ as fs)) -> Record (List.map field fs)
  | List (Paren, { node = Atom (Ident, "record"); _ } :: _) -> bad "type" "(record field+)" d
  | List (Paren, { node = Atom (Ident, "gadt"); _ } :: (_ :: _ as gs)) -> Gadt (List.map gctor gs)
  | List (Paren, { node = Atom (Ident, "gadt"); _ } :: _) -> bad "type" "(gadt gctor+)" d
  | _ -> Alias (ty d)

let is_derive (s : Sexp.t) = head_of s = Some "derive"

let derive (d : Sexp.t) =
  match d.node with
  | List (Paren, _ :: (_ :: _ as names)) -> List.map (fun n -> (ident "derive" "(derive ident+)" n).name) names
  | _ -> bad "derive" "(derive ident+)" d

(* the leading type attributes after a head: (lint-allow ..) forms, at most one bare [once],
   in any order, between the head and the definition that follows them. A head followed by [once] and
   nothing else would read [once] as an alias target: parse/reserved. *)
let type_attrs (h : Sexp.t) (l : Sexp.t list) =
  let rec go allows once = function
    | x :: r when is_lint_allow x -> go (lint_allow x :: allows) once r
    | (x : Sexp.t) :: r when is_ident "once" x ->
        if once then bad "type" "a single `once` after the type head" x;
        if r = [] || List.for_all (fun a -> is_lint_allow a || is_derive a) r then
          fail_with "parse/reserved" ~expected:"(type tyhead once tydef)"
            ~fixes:[ hint "give the once type its definition: (type (t a) once (record ..))" ] x
            "`once` is the affine attribute, not a type: write the definition after it"
        else go allows true r
    | d :: r -> (List.rev allows, once, d, r)
    | [] -> bad "type" "(type tyhead attr* tydef)" h
  in
  go [] false l

let decl form h d rest =
  let tname, tparams = tyhead form h in
  let tallow, tonce, d, rest = type_attrs h (d :: rest) in
  let keys_ok = match rest with dv :: _ when is_derive dv -> List.exists (fun n -> List.mem n [ "yojson"; "sexp"; "of-req-json"; "to-req-json"; "route-params"; "sql-conflict" ]) (derive dv) | _ -> false in
  let tdef = tydef ~keys_ok d in
  match rest with
  | dv :: rest' when is_derive dv -> ({ tname; tparams; tdef; derive = derive dv; tallow; tonce }, rest')
  | _ -> ({ tname; tparams; tdef; derive = []; tallow; tonce }, rest)

let type_shape = "(type tyhead once? (lint-allow ..)* tydef derive? (and tyhead once? (lint-allow ..)* tydef derive?)*)"

let type_decls (s : Sexp.t) args =
  match args with
  | h :: d :: rest ->
      let first, rest = decl "type" h d rest in
      let more (a : Sexp.t) =
        match a.node with
        | List (Paren, { node = Atom (Ident, "and"); _ } :: h :: d :: r) -> (
            match decl "and" h d r with
            | dl, [] -> dl
            | _, x :: _ -> bad "and" "(and tyhead once? (lint-allow ..)* tydef derive?)" x)
        | _ -> bad "type" type_shape a
      in
      first :: List.map more rest
  | _ -> bad "type" type_shape s

(* [sendable] on a signature type is kept (07 §2.3); [derive] is ignored here (derived items, 08 §3.4, are
   the deriver's). `(measure ..)` and `(invariant ..)` (06 §7.5) are the abstract-measure and invariant items. *)
let measure_sig_shape = "(measure name ((x : type)) : type)"
let measure_shape = "(measure name ((x : type)) : type body)"
let invariant_shape = "(invariant ((x : type)) pred)"

let params_list form shape (ps : Sexp.t) =
  match ps.node with
  | List (Paren, l) -> List.map param l
  | _ -> bad form shape ps

(* [(x : T)] with T a named type: the type an invariant is about. *)
let invariant_binder (b : Sexp.t) =
  match b.node with
  | List (Paren, [ one ]) -> (
      match param one with
      | _, (TName _ | TVar _) as r -> r
      | _ -> bad "invariant" "an invariant binder has a named type, (invariant ((x : T)) pred)" one)
  | _ -> bad "invariant" invariant_shape b

let private_shape = "(type tyhead tydef private)"
let private_msg = "`private` needs a variant or record definition: " ^ private_shape

(* [private] (02 §3.1) marks a variant or record definition only: anything else is refused at the atom *)
let bad_private (p : Sexp.t) =
  fail_with "parse/bad-form" ~expected:private_shape ~fixes:[ hint ("write it as " ^ private_shape) ] p
    private_msg

let private_def (p : Sexp.t) (d : tydef option) = match d with Some (Variant _ | Record _) -> () | _ -> bad_private p

(* the lowercase names written in [t] as [TVar]s (type variables, and unapplied lowercase type names) *)
let rec tyvar_names (t : Ast.ty) =
  match t with
  | TVar n -> [ n ]
  | TName (_, _, ts) | TTuple ts -> List.concat_map tyvar_names ts
  | TArrow (ps, r) -> List.concat_map (fun (_, t) -> tyvar_names t) ps @ tyvar_names r
  | TRefine (_, b, _) | TSendable b -> tyvar_names b
  | TResult (a, RowType e) -> tyvar_names a @ tyvar_names e
  | TResult (a, Row r) -> tyvar_names a @ List.concat_map (fun (_, ts) -> List.concat_map tyvar_names ts) r

(* the parameter names of a written arrow (its outermost one, [~x]/[?x] read as [x]) *)
let arrow_param_names (t : Ast.ty) =
  let strip n = if is_label n then String.sub n 1 (String.length n - 1) else n in
  let rec go (t : Ast.ty) = match t with TArrow (ps, _) -> List.filter_map (fun (n, _) -> Option.map strip n) ps | TRefine (_, b, _) | TSendable b -> go b | _ -> [] in
  go t

(* at most one (affine ..) and one (borrow ..); each affine name is a type
   variable of the item's written types, each borrow name one of its parameters, none twice.
   [forms]: the attribute forms as written, aligned with [attrs] *)
let check_affine_borrow ~params ~types (forms : Sexp.t list) (attrs : attr list) =
  let vars = List.concat_map tyvar_names types in
  let seen_kind = ref [] in
  List.iter2
    (fun (sx : Sexp.t) a ->
      let kind, names, ok, what =
        match a with
        | Affine ns -> ("affine", ns, (fun n -> List.mem n vars), "a type variable of its type")
        | Borrow ns -> ("borrow", ns, (fun n -> List.mem n params), "one of its parameters")
        | _ -> ("", [], (fun _ -> true), "")
      in
      if kind <> "" then (
        if List.mem kind !seen_kind then bad kind (Printf.sprintf "a single (%s ..) attribute" kind) sx;
        seen_kind := kind :: !seen_kind;
        let kids = match sx.node with List (Paren, _ :: ks) -> ks | _ -> [] in
        ignore
          (List.fold_left2
             (fun seen n (k : Sexp.t) ->
               if List.mem n seen then bad kind (Printf.sprintf "(%s name+), each name once" kind) k;
               if not (ok n) then
                 fail_with "parse/bad-form" ~expected:(Printf.sprintf "(%s name+)" kind)
                   ~fixes:[ hint (Printf.sprintf "name %s" what) ] k
                   (Printf.sprintf "`%s` in (%s ..) is not %s" n kind what);
               n :: seen)
             [] names kids)))
    forms attrs

let is_affine_borrow (a : Sexp.t) = match head_of a with Some ("affine" | "borrow") -> true | _ -> false

let affine_borrow (a : Sexp.t) : attr =
  match head_of a with
  | Some "affine" -> Affine (names_attr "affine" affine_shape a)
  | _ -> Borrow (names_attr "borrow" borrow_shape a)

let rec sigitem (it : Sexp.t) : sigitem =
  let attr d = is_ident "sendable" d || is_derive d in
  let plain = { tsendable = false; tprivate = false; sonce = false } in
  let sendable a = { plain with tsendable = is_ident "sendable" a } in
  match it.node with
  (* (type tyhead once ..) is the item without [once], marked once *)
  | List (Paren, ({ node = Atom (Ident, "type"); _ } as k) :: h :: o :: rest) when is_ident "once" o -> (
      ignore (tyhead "type" h);
      (match rest with x :: _ when is_ident "once" x -> bad "type" "a single `once` after the type head" x | _ -> ());
      match sigitem { it with node = List (Paren, k :: h :: rest) } with
      | SType (i, ps, d, a) -> SType (i, ps, d, { a with sonce = true })
      | other -> other)
  | List (Paren, [ { node = Atom (Ident, "type"); _ }; h ]) ->
      let i, ps = tyhead "type" h in
      SType (i, ps, None, plain)
  | List (Paren, [ { node = Atom (Ident, "type"); _ }; _; p ]) when is_ident "private" p -> bad_private p
  | List (Paren, [ { node = Atom (Ident, "type"); _ }; h; d ]) ->
      let i, ps = tyhead "type" h in
      if attr d then SType (i, ps, None, sendable d) else SType (i, ps, Some (tydef d), plain)
  | List (Paren, ({ node = Atom (Ident, "type"); _ } :: h :: d :: p :: rest))
    when is_ident "private" p && (match rest with [] -> true | [ a ] -> is_ident "sendable" a | _ -> false) ->
      let i, ps = tyhead "type" h in
      let d = if attr d then None else Some (tydef d) in
      private_def p d;
      SType (i, ps, d, { tsendable = rest <> []; tprivate = true; sonce = false })
  | List (Paren, [ { node = Atom (Ident, "type"); _ }; h; d; a ]) when attr a ->
      let i, ps = tyhead "type" h in
      SType (i, ps, Some (tydef d), sendable a)
  | List (Paren, [ { node = Atom (Ident, "val"); _ }; x; c; t ]) when is_ident ":" c ->
      SVal (ident "val" "(val x : type)" x, ty t, [], [])
  | List (Paren, { node = Atom (Ident, "val"); _ } :: x :: c :: t :: (_ :: _ as al))
    when is_ident ":" c && List.for_all (fun a -> is_lint_allow a || is_affine_borrow a) al ->
      let t' = ty t in
      let ab = List.map affine_borrow (List.filter is_affine_borrow al) in
      check_affine_borrow ~params:(arrow_param_names t') ~types:[ t' ] (List.filter is_affine_borrow al) ab;
      SVal (ident "val" "(val x : type)" x, t', List.map lint_allow (List.filter is_lint_allow al), ab)
  | List (Paren, [ { node = Atom (Ident, "macro"); _ }; m ]) -> SMacro (ident "macro" "(macro name)" m)
  | List (Paren, [ { node = Atom (Ident, "measure"); _ }; m; ps; c; r ]) when is_ident ":" c ->
      SMeasure (ident "measure" measure_sig_shape m, params_list "measure" measure_sig_shape ps, ty r)
  | List (Paren, { node = Atom (Ident, "measure"); _ } :: _) -> bad "measure" measure_sig_shape it
  | List (Paren, [ { node = Atom (Ident, "invariant"); _ }; b; p ]) ->
      let i, t = invariant_binder b in
      SInvariant (i, t, expr_raw p)
  | List (Paren, { node = Atom (Ident, "invariant"); _ } :: _) -> bad "invariant" invariant_shape it
  | List (Paren, { node = Atom (Ident, "lemma"); _ } :: m :: ps :: attrs) ->
      let params = lemma_params "lemma" lemma_sig_shape ps in
      SLemma (ident "lemma" lemma_sig_shape m, lemma_arrow it params attrs)
  | List (Paren, { node = Atom (Ident, "lemma"); _ } :: _) -> bad "lemma" lemma_sig_shape it
  | _ ->
      bad "sig" "a signature item: (type ..), (val x : type), (macro name), (measure m ((x : type)) : type) or (invariant ((x : type)) pred)" it

(* a sig whose items are all lists is an inline signature; one starting with an atom (sig Name ...) is a named one *)
let inline_sig (s : Sexp.t) =
  match s.node with
  | List (Paren, { node = Atom (Ident, "sig"); _ } :: items)
    when List.for_all (fun (i : Sexp.t) -> match i.node with List _ -> true | _ -> false) items ->
      Some (List.map sigitem items)
  | _ -> None

let sigexpr (s : Sexp.t) : sigexpr =
  match s.node with
  | Atom (Ident, n) ->
      let p, last = split_qual "functor" "a signature name" s n in
      SigName (p, last)
  | _ -> (
      match inline_sig s with Some items -> SigInline items | None -> bad "functor" "a signature name or (sig item*)" s)

let cap_ident form expected (s : Sexp.t) =
  match s.node with Atom (Ident, n) when is_cap n -> ident form expected s | _ -> bad form expected s

let qual_ident form expected (s : Sexp.t) =
  match s.node with
  | Atom (Ident, n) -> split_qual form expected s n
  | _ -> bad form expected s

let dotted form expected (s : Sexp.t) =
  match s.node with
  | Atom (Ident, n) ->
      let parts = String.split_on_char '.' n in
      if List.exists (fun p -> not (is_cap p)) parts then bad form expected s else parts
  | _ -> bad form expected s

let rec top_form (s : Sexp.t) : Ast.top =
  let mk t : Ast.top = { t; loc = s.span; path = s.path } in
  let sub (c : Sexp.t) = top_form c in
  match s.node with
  | List (Paren, { node = Atom (Ident, h); _ } :: args) -> (
      let sh shape = bad h shape s in
      match (h, args) with
      | "fn", name :: ps :: c :: ret_sx :: (_ :: _ as rest) when is_ident ":" c ->
          let params, labels = fn_params ps in
          let rev = List.rev rest in
          let forms = List.rev (List.tl rev) in
          let attrs = List.map attr forms and ret = ty ret_sx in
          check_affine_borrow
            ~params:(List.filter_map (fun ((i : ident), _) -> if i.name = "()" then None else Some i.name) params)
            ~types:(ret :: List.map snd params) forms attrs;
          mk
            (Fn
               { name = ident "fn" fn_shape name; params; labels; ret; ret_loc = ret_sx.span;
                 attrs; body = expr_raw (List.hd rev) })
      | "fn", _ -> sh fn_shape
      | "lemma", name :: ps :: (_ :: _ as rest) ->
          let params = lemma_params "lemma" lemma_shape ps in
          let rev = List.rev rest in
          let body = List.hd rev and attrs = List.rev (List.tl rev) in
          if is_contract_form body then
            bad "lemma" "a top-level lemma has a body; a bodiless lemma belongs in a (sig ..) or a .nli file" body;
          if not (List.exists (fun a -> head_of a = Some "ensures") attrs) then bad "lemma" lemma_shape s;
          let attrs = List.map attr attrs in
          mk
            (Fn
               { name = ident "lemma" lemma_shape name; params; labels = List.map (fun _ -> PNone) params;
                 ret = TName ([], "unit", []); ret_loc = name.span;
                 attrs = attrs @ [ Lemma ]; body = expr_raw body })
      | "lemma", _ -> sh lemma_shape
      | "val", name :: c :: t :: (_ :: _ as rest) when is_ident ":" c ->
          let rev = List.rev rest in
          let attrs = List.rev (List.tl rev) in
          if not (List.for_all (fun a -> is_lint_allow a || is_sql_unchecked a) attrs) then sh "(val name : type expr)";
          let vallow = List.map lint_allow (List.filter is_lint_allow attrs) in
          let vunchecked = List.map sql_unchecked (List.filter is_sql_unchecked attrs) in
          mk (Val { name = ident "val" "(val name : type expr)" name; ty = ty t; body = expr_raw (List.hd rev); vallow; vunchecked })
      | "val", _ -> sh "(val name : type expr)"
      | "type", _ -> mk (Type (type_decls s args))
      | "module", [ name; { node = List (Paren, [ f; a ]); _ } ] when (match (f.node, a.node) with
          | Atom (Ident, fn), Atom (Ident, an) -> is_cap fn && is_cap an | _ -> false) ->
          let shape = "(module Name (F Arg))" in
          mk (ModuleApp { name = cap_ident "module" shape name; functor_ = qual_ident "module" shape f;
                          arg = qual_ident "module" shape a })
      | "module", name :: rest ->
          let sg, body = sig_and_body rest in
          mk (Module { name = cap_ident "module" "(module Name sig? top*)" name; sg; body = List.map sub body })
      | "module", _ -> sh "(module Name sig? top*)"
      | "functor", name :: { node = List (Paren, (_ :: _ as ps)); _ } :: rest ->
          let shape = "(functor Name ((X : sigexpr)+) sig? top*)" in
          let p (x : Sexp.t) =
            match x.node with
            | List (Paren, [ n; c; se ]) when is_ident ":" c -> (ident "functor" shape n, sigexpr se)
            | _ -> bad "functor" shape x
          in
          let params = List.map p ps in
          let sg, body = sig_and_body rest in
          mk (Functor { name = cap_ident "functor" shape name; params; sg; body = List.map sub body })
      | "functor", _ -> sh "(functor Name ((X : sigexpr)+) sig? top*)"
      | "sig", name :: items -> mk (Sig { name = cap_ident "sig" "(sig Name sigitem*)" name; items = List.map sigitem items })
      | "sig", _ -> sh "(sig Name sigitem*)"
      | "open", [ m ] -> mk (Open (dotted "open" "(open Module)" m))
      | "open", _ -> sh "(open Module)"
      | "require", _ :: _ ->
          let lib (l : Sexp.t) =
            match l.node with
            | Atom (Ident, n) -> n
            | Atom (String, _) -> str "require" "(require lib+)" l
            | _ -> bad "require" "(require lib+)" l
          in
          mk (Require (List.map lib args))
      | "require", _ -> sh "(require lib+)"
      | "import", [ m ] -> mk (Import (dotted "import" "(import Module.Name (ocaml \"path\")?)" m, None))
      | "import", [ m; { node = List (Paren, [ o; p ]); _ } ] when is_ident "ocaml" o ->
          mk (Import (dotted "import" "(import Module.Name (ocaml \"path\")?)" m, Some (str "import" "(ocaml \"path\")" p)))
      | "import", _ -> sh "(import Module.Name (ocaml \"path\")?)"
      | "test", [ n; e ] -> mk (Test (str "test" "(test \"name\" expr)" n, expr_raw e))
      | "test", _ -> sh "(test \"name\" expr)"
      | "example", [ e ] ->
          if always_true e then
            fail_with "parse/bad-form" ~expected:"(example expr)" ~fixes:[ hint "state a claim that is false when the behaviour is wrong" ] e
              always_true_msg;
          mk (Example (expr_raw e))
      | "example", _ -> sh "(example expr)"
      | "test-io", [ n; e ] -> mk (TestIo (str "test-io" "(test-io \"name\" expr)" n, expr_raw e))
      | "test-io", _ -> sh "(test-io \"name\" expr)"
      | "property", [ n; { node = List (Paren, (_ :: _ as bs)); _ }; e ] ->
          let shape = "(property \"name\" ((x gen)+) expr)" in
          let b (x : Sexp.t) =
            match x.node with
            | List (Paren, [ v; g ]) -> (ident "property" shape v, expr_raw g)
            | _ -> bad "property" shape x
          in
          mk (Property (str "property" shape n, List.map b bs, expr_raw e))
      | "property", _ -> sh "(property \"name\" ((x gen)+) expr)"
      | "measure", [ name; ps; c; ret; body ] when is_ident ":" c ->
          let params = params_list "measure" measure_shape ps in
          ignore (List.fold_left (fun seen (i, _) -> add_binder seen i) [] params);
          mk
            (Measure
               { name = ident "measure" measure_shape name; params; ret = ty ret; ret_loc = ret.span; body = expr_raw body })
      | "measure", _ -> sh measure_shape
      | ("pred" | "qualifier"), [ name; ps; body ] ->
          let shape = Printf.sprintf "(%s name ((x : type)+) pred)" h in
          let params = params_list h shape ps in
          ignore (List.fold_left (fun seen (i, _) -> add_binder seen i) [] params);
          let name = ident h shape name and body = expr_raw body in
          mk (if h = "pred" then Pred { name; params; body } else Qualifier { name; params; body })
      | ("pred" | "qualifier"), _ -> sh (Printf.sprintf "(%s name ((x : type)+) pred)" h)
      | "invariant", [ b; p ] -> mk (Invariant { binder = invariant_binder b; body = expr_raw p })
      | "invariant", _ -> sh invariant_shape
      | ("defmacro" | "splice"), _ -> sh "no defmacro/splice after expansion (they are removed by the expander)"
      | _ -> sh "a top-level form: fn val type module functor sig open require import test test-io property example")
  | _ -> bad "top-level form" "a parenthesised top-level form" s

and sig_and_body rest =
  match rest with
  | first :: more -> ( match inline_sig first with Some items -> (Some items, more) | None -> (None, rest))
  | [] -> (None, [])

(* ---------- entry points ---------- *)

let run f =
  acc := [];
  idpaths := [];
  match f () with
  | v -> (Ok v, !acc)
  | exception Fail d -> (Error d, !acc)

let strict f s =
  match run (fun () -> f s) with
  | Ok v, [] -> Ok v
  | Ok _, ds -> Error ds
  | Error d, ds -> Error (ds @ [ d ])

let expr s = strict expr_raw s
let val_ty s = strict ty s
let ty s = strict ty s
let pat s = strict pat_checked s

(* One definition per name and namespace in a scope (the file's top level, a module or functor
   body): values (fn, val), modules (module, functor) and signatures. The second definition is
   parse/duplicate-binder, with the first as secondary. *)
let rec duplicate_defs (tops : Ast.top list) : Diag.t list =
  let defined (t : Ast.top) =
    match t.t with
    | Fn { name; _ } | Val { name; _ } | Measure { name; _ } -> [ ("value", name) ]
    | Module { name; _ } | ModuleApp { name; _ } | Functor { name; _ } -> [ ("module", name) ]
    | Sig { name; _ } -> [ ("sig", name) ]
    | _ -> []
  in
  let _, ds =
    List.fold_left
      (fun (seen, ds) (ns, (i : ident)) ->
        match List.find_opt (fun (ns', (j : ident)) -> ns = ns' && j.name = i.name && j.mark = i.mark) seen with
        | Some (_, first) ->
            let d =
              Diag.make ~code:"parse/duplicate-binder" ~span:i.loc ~path:i.ipath
                ~secondary:[ (first.loc, first.ipath, Printf.sprintf "`%s` is first defined here" i.name) ]
                ~fixes:[ hint (Printf.sprintf "rename or delete one of the two `%s` definitions" i.name) ]
                (Printf.sprintf "`%s` is defined twice in this scope" i.name)
            in
            (seen, ds @ [ d ])
        | None -> (seen @ [ (ns, i) ], ds))
      ([], []) (List.concat_map defined tops)
  in
  ds
  @ List.concat_map
      (fun (t : Ast.top) -> match t.t with Module { body; _ } | Functor { body; _ } -> duplicate_defs body | _ -> [])
      tops

let program (tops : Sexp.top list) : Ast.top list * Diag.t list =
  let ts, ds =
    List.fold_left
      (fun (ts, ds) (t : Sexp.top) ->
        if t.broken then (ts, ds)
        else
          match run (fun () -> top_form t.form) with
          | Ok v, d -> (v :: ts, ds @ d)
          | Error d, d0 -> (ts, ds @ d0 @ [ d ]))
      ([], []) tops
  in
  let ts = List.rev ts in
  (ts, ds @ duplicate_defs ts)
