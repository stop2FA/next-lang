(* Mark-aware printer for expanded programs (08 §4.2).

   A marked identifier keeps its `#n` suffix only when it names a marked LOCAL binder in
   scope (fn/lambda params, let/let?/letrec, match patterns, property and parallel binders).
   Core-form heads, operators, constructors and module-level names print bare.
   Scoping is approximate in one safe direction: every binder of a binding form is treated as
   in scope throughout that form. A reference can only keep a mark if an identical
   (name, mark) binder exists, so over-approximating scope cannot attach a wrong mark. *)

let local_binders (form : Sexp.t) : Sexp.t list =
  match form.node with
  | List (Paren, h :: rest) -> (
      match (Sexp.ident_name h, rest) with
      | Some ("fn" | "lemma"), _ :: ps :: _ -> Core_walk.params ps  (* the name is module-level *)
      | Some ("fn" | "lemma"), _ -> []
      | Some ("val" | "type" | "module" | "functor"), _ -> []
      | _ -> Core_walk.binders form)
  | _ -> []

let is_marked (a : Sexp.t) = a.mark <> None

(* Drop every mark that is not that of an in-scope marked binder. *)
let rec rewrite scope (sx : Sexp.t) : Sexp.t =
  match sx.node with
  | Atom (Ident, n) -> (
      match sx.mark with
      | Some _ when not (List.mem (n, sx.mark) scope) -> { sx with mark = None }
      | _ -> sx)
  | Atom _ -> sx
  | List (b, kids) ->
      let scope =
        List.filter_map
          (fun (a : Sexp.t) -> if is_marked a then Option.map (fun n -> (n, a.mark)) (Sexp.ident_name a) else None)
          (local_binders sx)
        @ scope
      in
      { sx with node = List (b, List.map (rewrite scope) kids) }

let rec strip (sx : Sexp.t) : Sexp.t =
  match sx.node with
  | Atom _ -> { sx with mark = None }
  | List (b, kids) -> { sx with mark = None; node = List (b, List.map strip kids) }

(* Under --raw every identifier must keep its meaning once marks are stripped. The walk
   keeps the binders in scope ((name, mark, id), innermost first) and resolves each reference
   twice: exactly (name AND mark) as now, and by name alone as after stripping. A different
   binder (or free vs bound) is a capture. A binder that would share its name with a binder
   already in scope under a different mark is a collision. Scoping follows the expander:
   let initialisers see only earlier bindings; each match arm is its own scope. *)
let find_collision tops : Diag.t option =
  let exception Found of Diag.t in
  let counter = ref 0 in
  let show n m = match m with Some k -> Printf.sprintf "%s#%d" n k | None -> n in
  let add scope (binders : Sexp.t list) =
    List.fold_left
      (fun scope (a : Sexp.t) ->
        match Sexp.ident_name a with
        | None -> scope
        | Some n ->
            (match List.find_opt (fun (n', m', _) -> n' = n && m' <> a.mark) scope with
            | Some (_, m', _) ->
                raise
                  (Found
                     (Diag.make ~code:"expand/hygiene-capture" ~span:a.span ~path:a.path
                        (Printf.sprintf "--raw would make binder `%s` collide with `%s`" (show n a.mark) (show n m'))))
            | None -> ());
            incr counter;
            (n, a.mark, !counter) :: scope)
      scope binders
  in
  let reference scope (a : Sexp.t) =
    match Sexp.ident_name a with
    | None -> ()
    | Some n ->
        let id = function Some (_, _, i) -> Some i | None -> None in
        let before = id (List.find_opt (fun (n', m', _) -> n' = n && m' = a.mark) scope) in
        let after, shadow = match List.find_opt (fun (n', _, _) -> n' = n) scope with
          | Some (_, m', i) -> (Some i, m') | None -> (None, None) in
        if before <> after then
          raise
            (Found
               (Diag.make ~code:"expand/hygiene-capture" ~span:a.span ~path:a.path
                  (Printf.sprintf "--raw would make `%s` refer to the binder `%s`" (show n a.mark) (show n shadow))))
  in
  let rec go scope (sx : Sexp.t) =
    match sx.node with
    | Atom (Ident, _) -> reference scope sx
    | Atom _ -> ()
    | List (Paren, h :: args) -> (
        let walk_all sc l = List.iter (go sc) l in
        match (Sexp.ident_name h, args) with
        | Some ("fn" | "lemma"), _ :: ps :: rest -> walk_all (add scope (Core_walk.params ps)) rest
        | Some "lambda", ps :: rest -> walk_all (add scope (Core_walk.params ps)) rest
        | Some ("let" | "let?"), { node = List (Paren, bl); _ } :: rest ->
            let sc =
              List.fold_left
                (fun sc (b : Sexp.t) ->
                  match b.node with
                  | List (Paren, [ p; e ]) -> go sc e; add sc (Core_walk.pattern_vars p)
                  | _ -> sc)
                scope bl
            in
            walk_all sc rest
        | Some "letrec", ({ node = List (Paren, fl); _ } as fs) :: rest ->
            let sc = add scope (List.concat_map (fun (f : Sexp.t) -> match f.node with
              | List (Paren, nm :: _) -> Core_walk.ident_atom nm | _ -> []) fl) in
            ignore fs;
            List.iter
              (fun (f : Sexp.t) ->
                match f.node with
                | List (Paren, _ :: ps :: body) -> walk_all (add sc (Core_walk.params ps)) body
                | _ -> ())
              fl;
            walk_all sc rest
        | Some "match", e :: clauses ->
            go scope e;
            List.iter
              (fun (c : Sexp.t) ->
                match c.node with
                | List (Paren, p :: body) ->
                    let sc = add scope (Core_walk.pattern_vars p) in
                    (* a guard `(when g)` is positional: walk g, not the word `when` *)
                    List.iter
                      (fun (b : Sexp.t) ->
                        match b.node with
                        | List (Paren, [ w; g ]) when Sexp.ident_name w = Some "when" && List.length body = 2 -> go sc g
                        | _ -> go sc b)
                      body
                | _ -> ())
              clauses
        | Some "property", _ :: ({ node = List (Paren, bl); _ }) :: rest ->
            let xs = List.concat_map (fun (b : Sexp.t) -> match b.node with
              | List (Paren, [ x; g ]) -> go scope g; Core_walk.ident_atom x | _ -> []) bl in
            walk_all (add scope xs) rest
        | Some "parallel", pool :: (_ :: _ as rest) ->
            go scope pool;
            let n = List.length rest in
            let xs = List.concat (List.mapi (fun i (b : Sexp.t) ->
              if i = n - 1 then [] else match b.node with
                | List (Paren, [ x; e ]) -> go scope e; Core_walk.ident_atom x | _ -> []) rest) in
            go (add scope xs) (List.nth rest (n - 1))
        | Some ("type" | "sig" | "defmacro" | "val" | "module" | "functor"), _ ->
            (* names are module-level; walk only value positions *)
            (match (Sexp.ident_name h, args) with
             | Some ("val" | "module" | "functor"), _ :: rest -> walk_all scope rest
             | _ -> ())
        | _ -> go scope h; walk_all scope args)
    | List (_, kids) -> List.iter (go scope) kids
  in
  try
    List.iter (fun (t : Sexp.top) -> if not t.broken then go [] t.form) tops;
    None
  with Found d -> Some d

let print tops =
  Fmt.format { Reader.tops; diags = [] }

let program ?(raw = false) (tops : Sexp.top list) : (string, Diag.t) result =
  let map f = List.map (fun (t : Sexp.top) -> if t.broken then t else { t with form = f t.form }) tops in
  if raw then
    match find_collision tops with Some d -> Error d | None -> Ok (print (map strip))
  else Ok (print (map (rewrite [])))
