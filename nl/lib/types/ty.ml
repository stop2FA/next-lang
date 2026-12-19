(* Internal type representation for the type checker (03 §4.3, §6.1).
   Distinct from [Ast.ty], which is surface syntax.

   Type and row variables are mutable cells; unification links them.
   Levels follow Rémy's scheme: a variable created at level [l] may be
   generalised by [generalize l'] iff [l > l']. Callers pass levels
   explicitly; there is no global current level.

   Error rows (03 §6.1) are OCaml-style polymorphic variant rows restricted
   to the error position of [result]: [tags] is the known tag set (kept
   sorted by name on resolution; one payload type per tag, [None] = nullary,
   multi-payload [(C T U)] is [Some (TTuple [T; U])]); [rest] is [Closed] or
   a row variable. After inference a closed row's [row_tags] is the exact
   tag set the emitter writes (11 §1.2). *)

type level = int

(* An arrow component's label: none, [~x] or [?x]. For [?x] the
   component type is the payload [T], as in OCaml. *)
type lbl = Nolabel | Labelled of string | Optional of string

type t = TVar of tv ref | TCon of path * t list | TArrow of lbl * t * t | TTuple of t list | TRow of row
and tv = Unbound of int * level | Link of t
and path = { modpath : string list; name : string }
and row = { tags : (string * t option) list; rest : rowrest }
and rowrest = Closed | RVar of rv ref
and rv = RUnbound of int * level | RLink of row

type scheme = { vars : int list; rvars : int list; body : t }

(* Ids are only used to name quantified variables inside a scheme; identity
   of live variables is physical identity of their [ref]. *)
let counter = ref 0

let fresh_id () =
  incr counter;
  !counter

let fresh_var level = TVar (ref (Unbound (fresh_id (), level)))
let fresh_rest level = RVar (ref (RUnbound (fresh_id (), level)))
let fresh_row level = { tags = []; rest = fresh_rest level }

let rec repr t = match t with TVar { contents = Link t' } -> repr t' | _ -> t

(* ---------- locally abstract constants and scoped equations ----------

   A locally abstract type is a rigid nullary constant [TCon ({ modpath = ["$abs"; id]; name }, [])]:
   no unification links it, so it needs no constructor of its own in [Ty.t], and every pass that
   matches [Ty.t] sees an ordinary nullary type constructor. Arm-local constants (index variables a GADT
   constructor leaves unconstrained) live under ["$abs"; id; "arm"] and carry a primed name.

   The per-arm type equations of a GADT match are one dynamically scoped set: [unify] and
   [equal] expand a constant through its equation. Outside GADT arms the set is [] and both
   take exactly the path they take for a program with no GADT. *)

let abstract ?(arm = false) name =
  let id = string_of_int (fresh_id ()) in
  if arm then { modpath = [ "$abs"; id; "arm" ]; name = name ^ "'" } else { modpath = [ "$abs"; id ]; name }

let is_abstract p = match p.modpath with "$abs" :: _ -> true | _ -> false
let is_arm_local p = match p.modpath with [ "$abs"; _; "arm" ] -> true | _ -> false

let equations : (path * t) list ref = ref []

let with_equations eqs f =
  let saved = !equations in
  equations := eqs;
  Fun.protect ~finally:(fun () -> equations := saved) f

(* The image of a constant with an equation in force, if any. *)
let equation_of t =
  match t with
  | TCon (p, []) when is_abstract p -> List.assoc_opt p !equations
  | _ -> None

(* [repr], then while the head is a constant with an equation, its image. A cyclic chain
   (never produced by refinement) stops at the first constant seen twice. *)
let expand t =
  if !equations = [] then repr t
  else
    let rec go seen t =
      let t = repr t in
      match t with
      | TCon (p, []) when is_abstract p && not (List.mem p seen) -> (
          match List.assoc_opt p !equations with Some t' -> go (p :: seen) t' | None -> t)
      | _ -> t
    in
    go [] t

let sort_tags tags = List.stable_sort (fun (a, _) (b, _) -> String.compare a b) tags

let prim name = TCon ({ modpath = []; name }, [])
let int_ = prim "int"
let float_ = prim "float"
let string_ = prim "string"
let char_ = prim "char"
let bool_ = prim "bool"
let unit_ = prim "unit"

(* ---------- row resolution ----------

   Two resolvers:
   - [view_row] is PURE: follows [RLink]s, concatenates tags, stable-sorts by
     name and KEEPS duplicate tags, so a payload conflict stays visible. It
     never binds a variable and never raises. Used by printing ([to_string]),
     [row_tags] and [is_closed_row] -- anything a diagnostic may call.
   - [repr_row] (below, with unification) canonicalises: duplicate tags have
     their payloads unified, one copy kept, [Row_payload_mismatch] on
     conflict. Used only by [unify], [generalize], [instantiate] and
     [subsumes_row].

   Duplicates arise because several rows may share one tail variable with
   different prefixes (e.g. [{}+p] and [{A int}+p]); when [p] is later bound
   to a row carrying [A], the second row resolves to [A] twice. *)

let collect_row r =
  let rec go acc r =
    match r.rest with
    | RVar { contents = RLink r' } -> go (List.rev_append r.tags acc) r'
    | rest -> (List.rev_append r.tags acc, rest)
  in
  let tags, rest = go [] r in
  (sort_tags (List.rev tags), rest)

let view_row r =
  let tags, rest = collect_row r in
  { tags; rest }

(* ---------- once types ----------

   [once ~decl ~affine t]: [t] is a once type. [decl p]: the declared type at [p] is once (a [once]
   definition, a sig-abstract [once] type, a .nli [once] item; any instantiation). [affine r]: the
   type variable cell [r] is declared affine by the definition being checked. The pass-through
   heads carry a component's once-ness: [option], [result], tuples and [Outcome.t] (hard-coded:
   a user type is once only by its own declaration); a row (an anonymous variant) is once when a
   tag's payload is (like a tuple). Arrows and everything else are not once. *)
let once_pass_through (p : path) =
  match p with
  | { modpath = []; name = "option" | "result" } | { modpath = [ "Outcome" ]; name = "t" } -> true
  | _ -> false

let rec once ~decl ~affine t =
  match repr t with
  | TVar r -> affine r
  | TCon (p, args) -> decl p || (once_pass_through p && List.exists (once ~decl ~affine) args)
  | TTuple ts -> List.exists (once ~decl ~affine) ts
  | TRow r -> List.exists (fun (_, p) -> match p with Some p -> once ~decl ~affine p | None -> false) (view_row r).tags
  | TArrow _ -> false

let row_tags r = (view_row r).tags
let app1 name a = TCon ({ modpath = []; name }, [ a ])
let list_ = app1 "list"
let option_ = app1 "option"
let ref_ = app1 "ref"
let array_ = app1 "array"
let result_ t e = TCon ({ modpath = []; name = "result" }, [ t; e ])
let arrows args r = List.fold_right (fun a acc -> TArrow (Nolabel, a, acc)) args r
let larrows args r = List.fold_right (fun (l, a) acc -> TArrow (l, a, acc)) args r
let lbl_text = function Nolabel -> "" | Labelled x -> "~" ^ x | Optional x -> "?" ^ x

let is_closed_row t =
  match repr t with TRow r -> ( match (view_row r).rest with Closed -> true | RVar _ -> false) | _ -> false

(* Replace the unbound variables whose ids are keys of [m] (pure: rows via [view_row]). *)
let subst m t =
  let rec go t =
    match repr t with
    | TVar { contents = Unbound (id, _) } as v -> ( match List.assoc_opt id m with Some x -> x | None -> v)
    | TVar _ as v -> v
    | TCon (p, a) -> TCon (p, List.map go a)
    | TArrow (l, a, b) -> TArrow (l, go a, go b)
    | TTuple ts -> TTuple (List.map go ts)
    | TRow r ->
        let r = view_row r in
        TRow { tags = List.map (fun (n, p) -> (n, Option.map go p)) r.tags; rest = r.rest }
  in
  go t

(* ---------- printing (02 §3.2) ---------- *)

(* A functor parameter's type [$param.F.X.t] (Modules) prints as written in the body, [X.t]. *)
let path_to_string p =
  match p.modpath with
  | "$param" :: _ :: rest -> String.concat "." (rest @ [ p.name ])
  | "$abs" :: _ -> p.name
  | mp -> String.concat "." (mp @ [ p.name ])

(* a .. z, aa .. az, ba .. *)
let rec var_name n = if n < 26 then String.make 1 (Char.chr (97 + n)) else var_name ((n / 26) - 1) ^ var_name (n mod 26)

(* One printer names type variables a, b, ... in order of first appearance across every type it
   prints, so types printed together (a node and its locals) share variable names. [names]: cells
   printed by a given (written) name; the others skip those names. *)
let printer ?(names = []) () =
  let names = ref names in
  let name_of r =
    match List.assq_opt r !names with
    | Some s -> s
    | None ->
        let rec pick k = let s = var_name k in if List.exists (fun (_, n) -> n = s) !names then pick (k + 1) else s in
        let s = pick (List.length !names) in
        names := (r, s) :: !names;
        s
  in
  fun t ->
  let b = Buffer.create 64 in
  let add = Buffer.add_string b in
  let rec go t =
    match repr t with
    | TVar r -> add (name_of r)
    | TCon (p, []) -> add (path_to_string p)
    | TCon (p, args) ->
        add "(";
        add (path_to_string p);
        List.iter (fun a -> add " "; go a) args;
        add ")"
    | TArrow _ as t ->
        let rec flat acc t = match repr t with TArrow (l, a, r) -> flat ((l, a) :: acc) r | r -> (List.rev acc, r) in
        let args, r = flat [] t in
        add "(->";
        List.iter
          (fun (l, a) ->
            add " ";
            match l with
            | Nolabel -> go a
            | Labelled _ | Optional _ -> add "("; add (lbl_text l); add " : "; go a; add ")")
          args;
        add " ";
        go r;
        add ")"
    | TTuple ts ->
        add "(tuple";
        List.iter (fun a -> add " "; go a) ts;
        add ")"
    | TRow r ->
        let r = view_row r in
        add "(|";
        List.iter
          (fun (tag, p) ->
            add " ";
            match p with
            | None -> add tag
            | Some p -> (
                add "(";
                add tag;
                (match repr p with TTuple ts -> List.iter (fun a -> add " "; go a) ts | p -> add " "; go p);
                add ")"))
          r.tags;
        (match r.rest with Closed -> () | RVar _ -> add " ..");
        add ")"
  in
  go t;
  Buffer.contents b

let to_string t = printer () t
let to_strings ?names ts =
  let p = printer ?names () in
  List.map p ts

(* ---------- unification ----------

   Unification with occurs check and level adjustment (Rémy), including
   error rows (03 §6.1): OCaml's [> ] row algorithm restricted to
   [result]'s error position. Orientation is (expected, actual)
   throughout; [Mismatch] carries the innermost clashing pair, the caller
   adds the outer types to its diagnostic.

   A failed [unify] may leave partial bindings (variables linked before the
   clash was found); standard HM. Callers report the error and do not keep
   unifying the same types. *)

exception Mismatch of t * t
exception Occurs of t
(* One tag with two incompatible payloads (03 §6.1, error/row-payload-mismatch);
   a missing payload is reported as [unit_]. *)
exception Row_payload_mismatch of string * t * t

(* Sorted-merge split of two sorted tag lists. *)
let split t1 t2 =
  let rec go both only1 only2 t1 t2 =
    match (t1, t2) with
    | [], [] -> (List.rev both, List.rev only1, List.rev only2)
    | x :: t1, [] -> go both (x :: only1) only2 t1 []
    | [], y :: t2 -> go both only1 (y :: only2) [] t2
    | ((n1, p1) as x) :: r1, ((n2, p2) as y) :: r2 ->
        let c = String.compare n1 n2 in
        if c = 0 then go ((n1, p1, p2) :: both) only1 only2 r1 r2
        else if c < 0 then go both (x :: only1) only2 r1 t2
        else go both only1 (y :: only2) t1 r2
  in
  go [] [] [] t1 t2

(* Check that the type variable [r] does not occur in [t] and lower every
   variable of [t] (type and row) to at most [level]. [whole] is the type
   reported by [Occurs]. *)
let rec adjust ~whole r level t =
  match repr t with
  | TVar r' when r' == r -> raise (Occurs whole)
  | TVar ({ contents = Unbound (id, l) } as r') -> if l > level then r' := Unbound (id, level)
  | TVar _ -> ()
  | TCon (_, args) | TTuple args -> List.iter (adjust ~whole r level) args
  | TArrow (_, a, b) -> adjust ~whole r level a; adjust ~whole r level b
  | TRow row -> adjust_row ~whole ~tv:(Some r) ~rv:None level row

(* Same for a row variable [rv] (and/or a type variable [tv]) inside a row. *)
and adjust_row ~whole ~tv ~rv level row =
  let row = repr_row row in
  List.iter
    (fun (_, p) -> match p with Some p -> adjust_any ~whole ~tv ~rv level p | None -> ())
    row.tags;
  match row.rest with
  | RVar r' when (match rv with Some r -> r' == r | None -> false) -> raise (Occurs whole)
  | RVar ({ contents = RUnbound (id, l) } as r') -> if l > level then r' := RUnbound (id, level)
  | _ -> ()

and adjust_any ~whole ~tv ~rv level t =
  match tv with
  | Some r -> adjust ~whole r level t
  | None -> (
      match repr t with
      | TVar ({ contents = Unbound (id, l) } as r') -> if l > level then r' := Unbound (id, level)
      | TVar _ -> ()
      | TCon (_, args) | TTuple args -> List.iter (adjust_any ~whole ~tv ~rv level) args
      | TArrow (_, a, b) -> adjust_any ~whole ~tv ~rv level a; adjust_any ~whole ~tv ~rv level b
      | TRow row -> adjust_row ~whole ~tv ~rv level row)

(* Bind row variable [r] (level [l]) to [{tags; rest}]: occurs check on the
   payloads and level adjustment, then link. *)
and bind_rv r l tags rest =
  let row = { tags; rest } in
  adjust_row ~whole:(TRow row) ~tv:None ~rv:(Some r) l row;
  r := RLink row

(* Under equations, linking [r] to [t] must also not make [r] occur in [t] through the image
   of a constant in [t] (e.g. [r := a] with [a = (list r)]). *)
and occurs_through_equations ~whole r t =
  let rec go seen t =
    match repr t with
    | TVar r' -> if r' == r then raise (Occurs whole) else seen
    | TCon (p, []) when is_abstract p && not (List.mem p seen) -> (
        match List.assoc_opt p !equations with Some t' -> go (p :: seen) t' | None -> seen)
    | TCon (_, args) | TTuple args -> List.fold_left go seen args
    | TArrow (_, a, b) -> go (go seen a) b
    | TRow row ->
        List.fold_left (fun seen (_, p) -> match p with Some p -> go seen p | None -> seen) seen (view_row row).tags
  in
  ignore (go [] t)

and unify expected actual =
  let e = repr expected and a = repr actual in
  if e == a then ()
  else
    match (e, a) with
    | TVar r1, TVar r2 when r1 == r2 -> ()
    | TVar ({ contents = Unbound (_, l) } as r), t | t, TVar ({ contents = Unbound (_, l) } as r) ->
        adjust ~whole:t r l t;
        if !equations <> [] then occurs_through_equations ~whole:t r t;
        r := Link t
    | TCon (p1, []), TCon (p2, []) when p1 = p2 -> ()
    | (TCon _, _ | _, TCon _) when !equations <> [] && (equation_of e <> None || equation_of a <> None) ->
        let e' = expand e and a' = expand a in
        (* A cyclic chain (never produced by refinement) leaves a constant with an equation. *)
        if equation_of e' <> None || equation_of a' <> None then raise (Mismatch (e, a)) else unify e' a'
    | TCon (p1, a1), TCon (p2, a2) ->
        if p1 = p2 && List.length a1 = List.length a2 then List.iter2 unify a1 a2 else raise (Mismatch (e, a))
    | TArrow (l1, x1, r1), TArrow (l2, x2, r2) ->
        if l1 <> l2 then raise (Mismatch (e, a));
        unify x1 x2;
        unify r1 r2
    | TTuple t1, TTuple t2 ->
        if List.length t1 = List.length t2 then List.iter2 unify t1 t2 else raise (Mismatch (e, a))
    | TRow r1, TRow r2 -> unify_row r1 r2
    | _ -> raise (Mismatch (e, a))

and unify_payload n p1 p2 =
  match (p1, p2) with
  | None, None -> ()
  | Some x, Some y -> ( try unify x y with Mismatch _ -> raise (Row_payload_mismatch (n, x, y)))
  | None, Some y -> raise (Row_payload_mismatch (n, unit_, y))
  | Some x, None -> raise (Row_payload_mismatch (n, x, unit_))

(* Canonicalising resolution (see [view_row]): unifies the payloads of a
   duplicated tag; raises [Row_payload_mismatch] on conflict. Merging may bind
   the tail, so resolve again until the rest is unbound or closed. *)
and repr_row r =
  let tags, rest = collect_row r in
  let rec dedup = function
    | (a, p) :: (b, q) :: tl when a = b ->
        unify_payload a p q;
        dedup ((a, p) :: tl)
    | x :: tl -> x :: dedup tl
    | [] -> []
  in
  let tags = dedup tags in
  match rest with RVar { contents = RLink _ } -> repr_row { tags; rest } | _ -> { tags; rest }

and unify_row r1 r2 =
  (* Unify the payloads of shared tags. Payload unification may bind either
     tail (a payload can mention the other row's tail), exposing new tags;
     so re-resolve and unify only the shared tags not yet unified, until no
     new shared tag appears. Each extra round handles at least one new tag
     name, so the loop is bounded by the number of tag names. *)
  let rec settle done_ r1 r2 =
    let r1 = repr_row r1 and r2 = repr_row r2 in
    let both, _, _ = split r1.tags r2.tags in
    match List.filter (fun (n, _, _) -> not (List.mem n done_)) both with
    | [] -> (r1, r2)
    | fresh ->
        List.iter (fun (n, p1, p2) -> unify_payload n p1 p2) fresh;
        settle (List.map (fun (n, _, _) -> n) fresh @ done_) r1 r2
  in
  let r1, r2 = settle [] r1 r2 in
  let _, only1, only2 = split r1.tags r2.tags in
  let mismatch () = raise (Mismatch (TRow r1, TRow r2)) in
  match (r1.rest, r2.rest) with
  | Closed, Closed -> if only1 <> [] || only2 <> [] then mismatch ()
  | Closed, RVar ({ contents = RUnbound (_, l) } as v2) ->
      if only2 <> [] then mismatch ();
      bind_rv v2 l only1 Closed
  | RVar ({ contents = RUnbound (_, l) } as v1), Closed ->
      if only1 <> [] then mismatch ();
      bind_rv v1 l only2 Closed
  | RVar v1, RVar v2 when v1 == v2 -> if only1 <> [] || only2 <> [] then mismatch ()
  | RVar ({ contents = RUnbound (_, l1) } as v1), RVar ({ contents = RUnbound (_, l2) } as v2) ->
      let rest = fresh_rest (min l1 l2) in
      bind_rv v2 l2 only1 rest;
      bind_rv v1 l1 only2 rest
  | _ -> mismatch () (* unreachable: repr_row leaves no RLink rest *)

(* Structural equality on resolved types (pure: rows via [view_row]):
   variables by cell identity, rows by resolved tag list and rest. *)
let rec equal t1 t2 =
  let t1, t2 = if !equations = [] then (repr t1, repr t2) else (expand t1, expand t2) in
  match (t1, t2) with
  | TVar r1, TVar r2 -> r1 == r2
  | TCon (p1, a1), TCon (p2, a2) -> p1 = p2 && List.length a1 = List.length a2 && List.for_all2 equal a1 a2
  | TArrow (l1, a1, b1), TArrow (l2, a2, b2) -> l1 = l2 && equal a1 a2 && equal b1 b2
  | TTuple t1, TTuple t2 -> List.length t1 = List.length t2 && List.for_all2 equal t1 t2
  | TRow r1, TRow r2 -> (
      let r1 = view_row r1 and r2 = view_row r2 in
      List.length r1.tags = List.length r2.tags
      && List.for_all2 (fun (n1, p1) (n2, p2) -> n1 = n2 && equal_payload p1 p2) r1.tags r2.tags
      &&
      match (r1.rest, r2.rest) with Closed, Closed -> true | RVar v1, RVar v2 -> v1 == v2 | _ -> false)
  | _ -> false

and equal_payload p1 p2 =
  match (p1, p2) with None, None -> true | Some a, Some b -> equal a b | _ -> false

(* Closed-row subsumption (03 §6.1): [sub] widens to [sup] iff both are
   closed and every tag of [sub] is in [sup] with an equal payload. Payloads
   are compared for structural equality after resolution, not unified, so a
   [false] answer never leaves payload bindings behind (only [repr_row]'s
   canonicalisation of duplicated tags may bind or raise). *)
let subsumes_row ~sub ~sup =
  let sub = repr_row sub and sup = repr_row sup in
  match (sub.rest, sup.rest) with
  | Closed, Closed ->
      List.for_all
        (fun (n, p) -> match List.assoc_opt n sup.tags with Some q -> equal_payload p q | None -> false)
        sub.tags
  | _ -> false

(* ---------- generalisation ---------- *)

(* Quantify every unbound type/row variable whose level is > [level].
   The body is a copy: quantified variables are replaced by private cells
   with fresh ids (one per original cell, keyed by physical identity, so
   hand-built ids cannot collide) so later unification of the original cells cannot
   disturb the scheme; non-quantified variables are shared as-is. *)
let generalize level t =
  let vars = ref [] and rvars = ref [] in
  let rec copy t =
    match repr t with
    | TVar ({ contents = Unbound (_, l) } as r) ->
        if l > level then (
          match List.assq_opt r !vars with
          | Some (_, v) -> v
          | None ->
              let id = fresh_id () in
              let v = TVar (ref (Unbound (id, l))) in
              vars := (r, (id, v)) :: !vars;
              v)
        else TVar r
    | TVar _ as v -> v (* unreachable: repr removed links *)
    | TCon (p, args) -> TCon (p, List.map copy args)
    | TArrow (l, a, r) -> let a = copy a in TArrow (l, a, copy r)
    | TTuple ts -> TTuple (List.map copy ts)
    | TRow r -> TRow (copy_row r)
  and copy_row r =
    let r = repr_row r in
    let tags = List.map (fun (n, p) -> (n, Option.map copy p)) r.tags in
    let rest =
      match r.rest with
      | RVar ({ contents = RUnbound (_, l) } as r) when l > level -> (
          match List.assq_opt r !rvars with
          | Some (_, v) -> v
          | None ->
              let id = fresh_id () in
              let v = RVar (ref (RUnbound (id, l))) in
              rvars := (r, (id, v)) :: !rvars;
              v)
      | rest -> rest
    in
    { tags; rest }
  in
  let body = copy t in
  { vars = List.rev_map (fun (_, (id, _)) -> id) !vars; rvars = List.rev_map (fun (_, (id, _)) -> id) !rvars; body }

let instantiate level s =
  let vmap = List.map (fun id -> (id, fresh_var level)) s.vars in
  let rmap = List.map (fun id -> (id, fresh_rest level)) s.rvars in
  let rec copy t =
    match repr t with
    | TVar { contents = Unbound (id, _) } as v -> ( match List.assoc_opt id vmap with Some v' -> v' | None -> v)
    | TVar _ as v -> v
    | TCon (p, args) -> TCon (p, List.map copy args)
    | TArrow (l, a, r) -> let a = copy a in TArrow (l, a, copy r)
    | TTuple ts -> TTuple (List.map copy ts)
    | TRow r ->
        let r = repr_row r in
        let tags = List.map (fun (n, p) -> (n, Option.map copy p)) r.tags in
        let rest =
          match r.rest with
          | RVar { contents = RUnbound (id, _) } as rv -> ( match List.assoc_opt id rmap with Some v -> v | None -> rv)
          | rest -> rest
        in
        TRow { tags; rest }
  in
  if s.vars = [] && s.rvars = [] then s.body else copy s.body

(* [t1] and [t2] are arrows that unify once every label is dropped but not as written: only
   their labels differ. Pure: both types are
   copied first (unbound type and row variables to fresh cells, one per original cell, shared
   by the two copies), and the trial unifications run on the copies. *)
let labels_differ_only t1 t2 =
  let is_arrow t = match repr t with TArrow _ -> true | _ -> false in
  is_arrow t1 && is_arrow t2
  &&
  let copies ~strip =
    let vars = ref [] and rvars = ref [] in
    let rec copy t =
      match repr t with
      | TVar ({ contents = Unbound (_, l) } as r) -> (
          match List.assq_opt r !vars with
          | Some v -> v
          | None ->
              let v = fresh_var l in
              vars := (r, v) :: !vars;
              v)
      | TVar _ as v -> v
      | TCon (p, args) -> TCon (p, List.map copy args)
      | TArrow (l, a, r) -> let a = copy a in TArrow ((if strip then Nolabel else l), a, copy r)
      | TTuple ts -> TTuple (List.map copy ts)
      | TRow r ->
          let r = view_row r in
          let tags = List.map (fun (n, p) -> (n, Option.map copy p)) r.tags in
          let rest =
            match r.rest with
            | RVar ({ contents = RUnbound (_, l) } as rv) -> (
                match List.assq_opt rv !rvars with
                | Some v -> v
                | None ->
                    let v = fresh_rest l in
                    rvars := (rv, v) :: !rvars;
                    v)
            | rest -> rest
          in
          TRow { tags; rest }
    in
    let c1 = copy t1 in
    (c1, copy t2)
  in
  let unifies (a, b) = match unify a b with () -> true | exception (Mismatch _ | Occurs _ | Row_payload_mismatch _) -> false in
  unifies (copies ~strip:true) && not (unifies (copies ~strip:false))
