(* Lemma erasure: before anything is emitted, every
   (lemma ..) declaration, every lemma-call statement and every bodiless signature lemma is removed.
   The drop is syntactic (the [Lemma] attribute on the declaration, the call's head resolving to a
   lemma) and unconditional: it never reads a proof result, so the output is the same with and
   without --no-refine. A lemma call is only ever a non-last [do] element outside a lemma body and
   its arguments are atoms (Total checks both), so removing it removes nothing that could fail,
   diverge or have an effect.

   A measure that program code calls only inside lemma bodies counts as uncalled and is not
   emitted (without --runtime-checks, which may instrument contracts that name it). *)

open Tast

let is_lemma_call = Tast.is_lemma_call

let rec map_expr f (e : expr) : expr =
  let go = map_expr f in
  let e =
    match e.e with
    | Lit _ | Var _ | Todo _ | Unreachable | Omit -> e
    | Ctor c -> { e with e = Ctor { c with args = List.map go c.args } }
    | List xs -> { e with e = List (List.map go xs) }
    | Tuple xs -> { e with e = Tuple (List.map go xs) }
    | Do xs -> { e with e = Do (List.map go xs) }
    | App (x, xs) -> { e with e = App (go x, List.map go xs) }
    | Record (fs, _fp) -> { e with e = Record (List.map (fun (n, x) -> (n, go x)) fs, _fp) }
    | Update (x, fs, p) -> { e with e = Update (go x, List.map (fun (n, y) -> (n, go y)) fs, p) }
    | Field (x, n, m, _fp) -> { e with e = Field (go x, n, m, _fp) }
    | Deref x -> { e with e = Deref (go x) }
    | Ref x -> { e with e = Ref (go x) }
    | Coerce (x, r) -> { e with e = Coerce (go x, r) }
    | RuntimeCheck (l, p, k) -> { e with e = RuntimeCheck (l, go p, go k) }
    | Assert (x, s) -> { e with e = Assert (go x, s) }
    | Assume x -> { e with e = Assume (go x) }
    | Lambda (ps, b) -> { e with e = Lambda (ps, go b) }
    | Let (bs, b) -> { e with e = Let (List.map (fun (p, x) -> (p, go x)) bs, go b) }
    | LetQ q -> { e with e = LetQ { q with binds = List.map (fun (p, x, r) -> (p, go x, r)) q.binds; body = go q.body } }
    | Letrec (fs, b) -> { e with e = Letrec (List.map (fun (n, ps, ls, x) -> (n, ps, ls, go x)) fs, go b) }
    | If (a, b, c) -> { e with e = If (go a, go b, go c) }
    | Match (s, cls) -> { e with e = Match (go s, List.map (fun (c : clause) -> { c with guard = Option.map go c.guard; body = go c.body }) cls) }
    | Set (a, b) -> { e with e = Set (go a, go b) }
    | Div (a, b) -> { e with e = Div (go a, go b) }
    | Rem (a, b) -> { e with e = Rem (go a, go b) }
    | SetField (a, n, b, _fp) -> { e with e = SetField (go a, n, go b, _fp) }
    | Parallel p -> { e with e = Parallel { pool = go p.pool; binds = List.map (fun (n, x) -> (n, go x)) p.binds; body = go p.body } }
    | Unsafe (x, r) -> { e with e = Unsafe (go x, r) }
  in
  f e

(* the lemma-call statements of every [do]; a [do] left with one element is that element, as if
   the calls had never been written *)
let drop_calls (e : expr) =
  map_expr
    (fun e ->
      match e.e with
      | Do xs when List.exists is_lemma_call xs -> (
          match List.filter (fun x -> not (is_lemma_call x)) xs with [ x ] -> x | xs -> { e with e = Do xs })
      | _ -> e)
    e

(* every [def] path the expression mentions *)
let refs (e : expr) =
  let acc = ref [] in
  ignore (map_expr (fun e -> (match e.e with Var { def = Some p; _ } -> acc := p :: !acc | _ -> ()); e) e);
  !acc

(* a measure's program calls in a lemma body: logic ([assert]/[assume]) aside *)
let calls (e : expr) =
  let acc = ref [] in
  let rec walk (e : expr) =
    match e.e with
    | Assert _ | Assume _ -> ()
    | Var { def = Some p; _ } -> acc := p :: !acc
    | _ -> children e |> List.iter walk
  and children (e : expr) =
    match e.e with
    | Lit _ | Var _ | Todo _ | Unreachable | Omit -> []
    | Ctor { args; _ } | List args | Tuple args | Do args -> args
    | App (x, xs) -> x :: xs
    | Record (fs, _) -> List.map snd fs
    | Update (x, fs, _) -> x :: List.map snd fs
    | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) | Lambda (_, x) | Unsafe (x, _) -> [ x ]
    | RuntimeCheck (_, p, k) -> [ p; k ]
    | Assert (x, _) | Assume x -> [ x ]
    | Let (bs, b) -> List.map snd bs @ [ b ]
    | LetQ { binds; body; _ } -> List.map (fun (_, x, _) -> x) binds @ [ body ]
    | Letrec (fs, b) -> List.map (fun (_, _, _, x) -> x) fs @ [ b ]
    | If (a, b, c) -> [ a; b; c ]
    | Match (s, cls) -> s :: List.concat_map (fun (c : clause) -> Option.to_list c.guard @ [ c.body ]) cls
    | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> [ a; b ]
    | Parallel { pool; binds; body } -> (pool :: List.map snd binds) @ [ body ]
  in
  walk e;
  !acc

let drop_sig = List.filter (function SigVal (_, _, { wlemma = true; _ }) -> false | _ -> true)

(* The scope laid out again without its lemmas (the output is the
   hand-deleted file's). Order's rule (source order, a fn SCC at its first member, callees placed
   just before their callers) is re-run over the remaining fns and measures, with the call graph of
   the erased bodies: a group only a lemma held together splits, and a fn a lemma call hoisted goes
   back to where it is written. [fns] in source order; [others] the scope's other tops in order. *)
let relayout mp (fns : (fn * bool) list) (others : top list) : top list =
  let fa = Array.of_list fns in
  let n = Array.length fa in
  let index_of p =
    let r = ref None in
    Array.iteri (fun i ((f : fn), _) -> if !r = None && mp @ [ f.name ] = p then r := Some i) fa;
    !r
  in
  let index_of_name x =
    let r = ref None in
    Array.iteri (fun i ((f : fn), _) -> if !r = None && f.name = x then r := Some i) fa;
    !r
  in
  let succ =
    Array.map
      (fun ((f : fn), _) ->
        let paths = List.concat_map refs (f.body :: List.map snd f.contracts) in
        let decr =
          List.concat_map
            (function
              | Ast.Decreases s -> (
                  match Core_parse.expr s with
                  | Ok e -> List.filter (fun x -> not (List.mem_assoc x f.params)) (Order.free e)
                  | Error _ -> [])
              | _ -> [])
            f.attrs
        in
        List.sort_uniq compare (List.filter_map index_of paths @ List.filter_map index_of_name decr))
      fa
  in
  let comps = Array.of_list (Order.sccs n (fun i -> succ.(i))) in
  let comp_of = Array.make n 0 in
  Array.iteri (fun c ms -> List.iter (fun i -> comp_of.(i) <- c) ms) comps;
  let placed = Array.make (Array.length comps) false in
  let out = ref [] in
  let rec place c =
    if not placed.(c) then (
      placed.(c) <- true;
      let members = comps.(c) in
      List.iter (fun i -> List.iter (fun j -> if comp_of.(j) <> c then place comp_of.(j)) succ.(i)) members;
      let recursive = List.length members > 1 || List.exists (fun i -> List.mem i succ.(i)) members in
      let t =
        match List.map (fun i -> fa.(i)) members with
        | [ (f, true) ] -> TMeasure { f with recursive }
        | fs -> TFn (List.map (fun ((f : fn), _) -> { f with recursive }) fs)
      in
      out := t :: !out)
  in
  let rest = ref (List.mapi (fun k t -> (k, t)) others) in
  let flush upto =
    let now, later = List.partition (fun (k, _) -> k < upto) !rest in
    List.iter (fun (_, t) -> out := t :: !out) now;
    rest := later
  in
  Array.iteri
    (fun i ((f : fn), _) ->
      flush (snd f.src);
      place comp_of.(i))
    fa;
  flush max_int;
  List.rev !out

let rec erase_tops mp (ts : top list) : top list =
  let lemma_free = List.for_all (fun (f : fn) -> not (is_lemma f)) in
  let has_call e =
    let found = ref false in
    ignore (map_expr (fun e -> if is_lemma_call e then found := true; e) e);
    !found
  in
  let touched =
    List.exists
      (function
        | TFn fs -> (not (lemma_free fs)) || List.exists (fun (f : fn) -> has_call f.body) fs
        | TMeasure f -> has_call f.body
        | _ -> false)
      ts
  in
  let ts =
    List.filter_map
      (function
        | TFn fs -> (
            match List.filter (fun f -> not (is_lemma f)) fs with
            | [] -> None
            | kept -> Some (TFn (List.map (fun (f : fn) -> { f with body = drop_calls f.body }) kept)))
        | TVal v -> Some (TVal { v with body = drop_calls v.body })
        | TTest (n, b) -> Some (TTest (n, drop_calls b))
        | TTestIo (n, b) -> Some (TTestIo (n, drop_calls b))
        | TProperty p -> Some (TProperty { p with binds = List.map (fun (n, g) -> (n, drop_calls g)) p.binds; body = drop_calls p.body })
        | TModule m -> Some (TModule { m with sg = Option.map drop_sig m.sg; body = erase_tops (mp @ [ m.name ]) m.body })
        | TFunctor m ->
            Some
              (TFunctor
                 { m with params = List.map (fun (x, n, items) -> (x, n, drop_sig items)) m.params; sg = Option.map drop_sig m.sg;
                   body = erase_tops (mp @ [ m.name ]) m.body })
        | TSig s -> Some (TSig { s with items = drop_sig s.items })
        | t -> Some t)
      ts
  in
  if not touched then ts
  else
    let fns =
      List.concat_map (function TFn fs -> List.map (fun f -> (f, false)) fs | TMeasure f -> [ (f, true) ] | _ -> []) ts
      |> List.stable_sort (fun ((a : fn), _) ((b : fn), _) -> compare (fst a.src) (fst b.src))
    in
    relayout mp fns (List.filter (function TFn _ | TMeasure _ -> false | _ -> true) ts)

(* the lemma bodies of [ts] and the measures with their paths *)
let rec lemma_bodies mp ts =
  List.concat_map
    (function
      | TFn fs -> List.filter_map (fun f -> if is_lemma f then Some f.body else None) fs
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> lemma_bodies (mp @ [ name ]) body
      | _ -> [])
    ts

let rec measures mp ts =
  List.concat_map
    (function
      | TMeasure f -> [ (mp @ [ f.name ], f) ]
      | TModule { name; body; _ } | TFunctor { name; body; _ } -> measures (mp @ [ name ]) body
      | _ -> [])
    ts

let rec sig_measures ts =
  let of_items = List.filter_map (function SigMeasure (n, _, _, _) -> Some n | _ -> None) in
  List.concat_map
    (function
      | TModule { sg; body; _ } -> of_items (Option.value sg ~default:[]) @ sig_measures body
      | TFunctor { params; sg; body; _ } ->
          List.concat_map (fun (_, _, items) -> of_items items) params @ of_items (Option.value sg ~default:[]) @ sig_measures body
      | TSig { items; _ } -> of_items items
      | _ -> [])
    ts

(* every expression of the (erased) tops but the measures' bodies *)
let rec code ts =
  List.concat_map
    (function
      | TFn fs -> List.concat_map (fun (f : fn) -> f.body :: List.map snd f.contracts) fs
      | TVal { body; _ } | TTest (_, body) | TTestIo (_, body) -> [ body ]
      | TProperty { binds; body; _ } -> body :: List.map snd binds
      | TModule { body; _ } | TFunctor { body; _ } -> code body
      | _ -> [])
    ts

let rec drop_measures gone mp ts =
  List.filter_map
    (function
      | TMeasure f when List.mem (mp @ [ f.name ]) gone -> None
      | TModule m -> Some (TModule { m with body = drop_measures gone (mp @ [ m.name ]) m.body })
      | TFunctor m -> Some (TFunctor { m with body = drop_measures gone (mp @ [ m.name ]) m.body })
      | t -> Some t)
    ts

let file ~runtime_checks (f : file) : file =
  let lemmas = lemma_bodies [] f.tops in
  let tops = erase_tops [] f.tops in
  let tops =
    if runtime_checks || lemmas = [] then tops
    else
      let ms = measures [] f.tops in
      let in_sig = sig_measures f.tops @ List.filter_map (function SigMeasure (n, _, _, _) -> Some n | _ -> None) (Option.value f.file_sig ~default:[]) in
      let called = List.concat_map calls lemmas in
      let cands = List.filter (fun (p, (m : fn)) -> List.mem p called && not (List.mem m.name in_sig)) ms in
      let used = List.concat_map refs (code tops) in
      (* a candidate stays when the remaining code or a kept measure's body calls it *)
      let rec fix gone =
        let kept = List.filter (fun (p, _) -> not (List.mem p gone)) ms in
        let used = used @ List.concat_map (fun (_, (m : fn)) -> refs m.body) kept in
        let gone' = List.filter (fun p -> not (List.mem p used)) gone in
        if List.length gone' = List.length gone then gone else fix gone'
      in
      let gone = fix (List.map fst cands) in
      if gone = [] then tops else drop_measures gone [] tops
  in
  { f with tops; file_sig = Option.map drop_sig f.file_sig }
