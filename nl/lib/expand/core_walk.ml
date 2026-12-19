(* Shapes of the core forms (02 §3): which child positions are expressions, patterns,
   types or binders, and which identifiers a form binds. Used by the expander's walk and
   by Macro.parse's template-binder check. *)

type slot = Expr | Pat | Type | Binder | Opaque | Clauses | Bindings | Params | Tops

let fn_attrs = [ "partial"; "decreases"; "requires"; "ensures"; "budget"; "lint-allow" ]

(* [slots ~arity head idx]: kind of child [idx] (1-based after the head) of a form headed
   [head] with [arity] children after the head. [arity] only matters for forms whose last
   child differs from the middle ones (fn, parallel). *)
let slots ~arity head idx =
  let last = idx = arity in
  match head with
  | "fn" | "measure" -> (
      match idx with 1 -> Binder | 2 -> Params | 3 -> Opaque | 4 -> Type | _ -> if last then Expr else Opaque)
  (* (lemma name params attr* body) (06 §5): the attributes of a fn, the body last *)
  | "lemma" -> ( match idx with 1 -> Binder | 2 -> Params | _ -> if last then Expr else Opaque)
  | "val" -> ( match idx with 1 -> Binder | 2 -> Opaque | 3 -> Type | _ -> if last then Expr else Opaque)
  | "module" -> if idx = 1 then Binder else Tops
  | "functor" -> ( match idx with 1 -> Binder | 2 -> Opaque | _ -> Tops)
  | "type" | "sig" | "open" | "require" | "import" | "defmacro" -> Opaque
  | "pred" | "qualifier" -> ( match idx with 1 -> Binder | 2 -> Params | _ -> Expr)
  | "invariant" -> ( match idx with 1 -> Params | _ -> Expr)
  | "splice" -> Tops
  | "test" | "test-io" -> if idx = 1 then Opaque else Expr
  | "property" -> ( match idx with 1 -> Opaque | 2 -> Bindings | _ -> Expr)
  | "lambda" -> if idx = 1 then Params else Expr
  | "let" | "let?" | "letrec" -> if idx = 1 then Bindings else Expr
  | "match" -> if idx = 1 then Expr else Clauses
  | "parallel" -> if idx = 1 || last then Expr else Bindings
  | ":" -> if idx = 1 then Expr else Type
  | "." -> if idx = 1 then Expr else Opaque
  | "unsafe_sendable" -> if idx = 1 then Expr else Opaque
  | "todo" | "assert" | "assume" -> Opaque  (* string / predicate children *)
  | _ -> Expr

let is_binder_atom (s : Sexp.t) =
  match s.node with
  | Atom (Ident, x) ->
      x <> "_" && x <> "" && (match x.[0] with 'a' .. 'z' | '_' -> true | _ -> false)
      && (not (String.contains x '.')) && x <> "true" && x <> "false" && x <> "..."
  | _ -> false

let rec pattern_vars (p : Sexp.t) : Sexp.t list =
  match p.node with
  | Atom _ -> if is_binder_atom p then [ p ] else []
  | List (Paren, h :: rest) -> (
      match Sexp.ident_name h with
      | Some ":" -> ( match rest with q :: _ -> pattern_vars q | [] -> [])
      | Some ("as" | "or" | "::" | "tuple") -> List.concat_map pattern_vars rest
      | Some x when x <> "" && x.[0] >= 'A' && x.[0] <= 'Z' -> List.concat_map pattern_vars rest
      | _ -> List.concat_map pattern_vars (h :: rest))
  | List (_, l) -> List.concat_map pattern_vars l

(* the binder [x] of a labelled or optional parameter's name [~x] / [?x]: the
   label is the binder's name *)
let label_binder (p : Sexp.t) =
  match p.node with
  | Atom (Ident, n) when String.length n > 1 && (n.[0] = '~' || n.[0] = '?') && n.[String.length n - 1] <> ':' ->
      let b = { p with node = Atom (Ident, String.sub n 1 (String.length n - 1)) } in
      if is_binder_atom b then [ b ] else []
  | _ -> []

(* binder of one parameter: `x`, `(x : t)`, `~x`, `(~x : t)`, `?x`, `(?x : t)`, `(?x : t = d)` *)
let param_binder (p : Sexp.t) =
  match p.node with
  | Atom _ -> if is_binder_atom p then [ p ] else label_binder p
  | List (Paren, x :: _) when is_binder_atom x -> [ x ]
  | List (Paren, x :: _) -> label_binder x
  | _ -> []

let params (ps : Sexp.t) =
  match ps.node with List (Paren, l) -> List.concat_map param_binder l | _ -> []

let ident_atom (s : Sexp.t) = match s.node with Atom (Ident, _) -> [ s ] | _ -> []

(* first element of each `(x e)` / `(pat e)` binding *)
let binding_heads (bs : Sexp.t) =
  match bs.node with
  | List (Paren, l) -> List.filter_map (fun (b : Sexp.t) -> match b.node with List (Paren, x :: _) -> Some x | _ -> None) l
  | _ -> []

let binders (form : Sexp.t) : Sexp.t list =
  match form.node with
  | List (Paren, h :: rest) -> (
      match (Sexp.ident_name h, rest) with
      | Some ("fn" | "lemma" | "measure" | "pred" | "qualifier"), n :: ps :: _ -> ident_atom n @ params ps
      | Some "invariant", ps :: _ -> params ps
      | Some "fn", [ n ] -> ident_atom n
      | Some "lambda", ps :: _ -> params ps
      | Some ("let" | "let?"), bs :: _ -> List.concat_map pattern_vars (binding_heads bs)
      | Some "letrec", { node = List (Paren, fs); _ } :: _ ->
          List.concat_map
            (fun (f : Sexp.t) ->
              match f.node with
              | List (Paren, n :: ps :: _) -> ident_atom n @ params ps
              | List (Paren, [ n ]) -> ident_atom n
              | _ -> [])
            fs
      | Some "match", _ :: clauses ->
          List.concat_map
            (fun (c : Sexp.t) -> match c.node with List (Paren, p :: _) -> pattern_vars p | _ -> [])
            clauses
      | Some "property", _ :: bs :: _ -> List.concat_map ident_atom (binding_heads bs)
      | Some "parallel", _ :: mid ->
          let mid = List.filteri (fun i _ -> i < List.length mid - 1) mid in
          List.concat_map
            (fun (b : Sexp.t) -> match b.node with List (Paren, [ x; _ ]) -> ident_atom x | _ -> [])
            mid
      | Some ("val" | "module" | "functor"), n :: _ -> ident_atom n
      | Some "type", n :: _ -> (
          match n.node with
          | Atom (Ident, _) -> [ n ]
          | List (Paren, x :: _) -> ident_atom x
          | _ -> [])
      | _ -> [])
  | _ -> []
