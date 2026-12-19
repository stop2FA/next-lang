(* A-normalisation (11 §2): OCaml evaluates operands right to left, nl left to right. Where an
   operand list has two or more non-trivial operands and at least one of them is not pure-safe,
   every non-trivial operand is bound, in source order, to a fresh [tN] before the operation.
   Operand lists: an application (the function position counts), tuple, list, record, record
   update, constructor arguments, [set!], checked division. [and]/[or] short-circuit and are left
   alone; [=>] is strict in nl but emitted as [||], so a non-trivial right operand is always bound.
   Names [t1], [t2], ... are numbered per call of [normalize] (one per top-level definition), skipping
   any name the definition already uses. *)

open Tast

let rec trivial (e : expr) =
  match e.e with
  | Lit _ | Var _ | Lambda _ | Omit -> true
  | Ctor { args; _ } -> List.for_all trivial args
  | Field ({ e = Var _; _ }, _, false, _) -> true
  | Unsafe (x, _) -> trivial x
  | _ -> false

let is_arrow t = match Ty.repr t with Ty.TArrow _ -> true | _ -> false

let rec pure_safe (e : expr) =
  match e.e with
  | Lit _ | Var _ | Lambda _ | Omit -> true
  | Ctor { args; _ } | Tuple args | List args -> List.for_all pure_safe args
  | Record (fs, _) -> List.for_all (fun (_, x) -> pure_safe x) fs
  | Field (x, _, false, _) -> pure_safe x
  | Unsafe (x, _) -> pure_safe x
  | App ({ e = Var { pure = true; _ }; _ }, args) ->
      List.for_all (fun (a : expr) -> pure_safe a && not (is_arrow a.ty)) args
  | _ -> false

let short_circuit (f : expr) = match f.e with Var { ml = "and" | "or"; path = []; pure = true; _ } -> true | _ -> false

(* Every name a definition binds or references, so fresh names cannot capture. *)
let names (e : expr) =
  let acc = Hashtbl.create 16 in
  (* nl spellings and their OCaml spellings ([t1!] is OCaml [t1]) *)
  let add n = Hashtbl.replace acc n (); Hashtbl.replace acc (Mlname.value n) () in
  let rec pat = function
    | PWild | PLit _ -> ()
    | PVar n -> add n
    | PCtor (_, ps, _, _, _) | PList ps | PTuple ps | POr ps -> List.iter pat ps
    | PCons (a, b) -> pat a; pat b
    | PRecord (fs, _) -> List.iter (fun (_, v, _) -> add v) fs
    | PAs (p, n) -> pat p; add n
  in
  let rec go (e : expr) =
    match e.e with
    | Var { ml; _ } -> add ml
    | Lit _ | Todo _ | Unreachable | Omit -> ()
    | Ctor { args; _ } | List args | Tuple args | Do args -> List.iter go args
    | App (f, xs) -> go f; List.iter go xs
    | Record (fs, _) -> List.iter (fun (_, x) -> go x) fs
    | Update (x, fs, _) -> go x; List.iter (fun (_, y) -> go y) fs
    | Field (x, _, _, _) | Deref x | Ref x | Coerce (x, _) -> go x
    | Lambda (ps, b) -> List.iter (fun (n, _) -> add n) ps; go b
    | Let (bs, b) -> List.iter (fun (p, x) -> pat p; go x) bs; go b
    | LetQ { binds; body; _ } -> List.iter (fun (p, x, _) -> pat p; go x) binds; go body
    | Letrec (fs, b) -> List.iter (fun (n, ps, _, x) -> add n; List.iter (fun (p, _) -> add p) ps; go x) fs; go b
    | If (a, b, c) -> go a; go b; go c
    | Match (s, cls) -> go s; List.iter (fun c -> pat c.pat; Option.iter go c.guard; go c.body) cls
    | Set (a, b) | Div (a, b) | Rem (a, b) | SetField (a, _, b, _) -> go a; go b
    | RuntimeCheck (_, p, k) -> go p; go k
    | Assert (x, _) | Assume x | Unsafe (x, _) -> go x
    | Parallel { pool; binds; body } -> go pool; List.iter (fun (n, x) -> add n; go x) binds; go body
  in
  go e;
  acc

let normalize (e : expr) : expr =
  let used = names e in
  let counter = ref 0 in
  let rec fresh () =
    incr counter;
    let n = "t" ^ string_of_int !counter in
    if Hashtbl.mem used n then fresh () else n
  in
  (* Normalise the operands [xs] of one operation; [rebuild] makes the node from the new operands. *)
  let rec operands ?(force = false) (e : expr) (xs : expr list) (rebuild : expr list -> expr_desc) : expr =
    let nontrivial = List.filter (fun x -> not (trivial x)) xs in
    if force || (List.length nontrivial >= 2 && List.exists (fun x -> not (pure_safe x)) nontrivial) then
      let binds, xs' =
        List.fold_left
          (fun (binds, out) (x : expr) ->
            if trivial x then (binds, go x :: out)
            else
              let n = fresh () in
              let x' = go x in
              ((PVar n, x') :: binds, { x' with e = Var { ml = n; path = []; pure = false; def = None; nli = None; lemma = false } } :: out))
          ([], []) xs
      in
      let inner = { e with e = rebuild (List.rev xs') } in
      List.fold_left (fun body b -> { e with e = Let ([ b ], body) }) inner binds
    else { e with e = rebuild (List.map go xs) }
  and go (e : expr) : expr =
    let same d = { e with e = d } in
    match e.e with
    | Lit _ | Var _ | Todo _ | Unreachable | Omit -> e
    | Assert _ | Assume _ -> e (* emitted as (), never instrumented here *)
    | App (f, xs) when short_circuit f -> same (App (f, List.map go xs))
    (* [=>] is strict in nl (02 §4) but emitted as [(not a) || b]: a non-trivial [b] is bound first *)
    | App (({ e = Var { ml = "=>"; path = []; pure = true; _ }; _ } as f), [ a; b ]) when not (trivial b) ->
        operands ~force:true e [ a; b ] (function [ a; b ] -> App (f, [ a; b ]) | _ -> assert false)
    | App (f, xs) -> operands e (f :: xs) (function f :: xs -> App (f, xs) | [] -> assert false)
    | Tuple xs -> operands e xs (fun xs -> Tuple xs)
    | List xs -> operands e xs (fun xs -> List xs)
    | Ctor ({ fields = Some fs; _ } as c) ->
        (* an inline record: its operands are bound in the order written, then put back in place *)
        let written = List.map (fun (_, i) -> List.nth c.args i) fs in
        operands e written (fun xs ->
            let placed = List.combine (List.map snd fs) xs in
            Ctor { c with args = List.mapi (fun i a -> match List.assoc_opt i placed with Some x -> x | None -> a) c.args })
    | Ctor c -> operands e c.args (fun args -> Ctor { c with args })
    | Record (fs, _fp) -> operands e (List.map snd fs) (fun xs -> Record (List.combine (List.map fst fs) xs, _fp))
    | Update (r, fs, p) ->
        operands e (r :: List.map snd fs) (function
          | r :: xs -> Update (r, List.combine (List.map fst fs) xs, p)
          | [] -> assert false)
    | Set (a, b) -> operands e [ a; b ] (function [ a; b ] -> Set (a, b) | _ -> assert false)
    | SetField (a, f, b, _fp) -> operands e [ a; b ] (function [ a; b ] -> SetField (a, f, b, _fp) | _ -> assert false)
    | Div (a, b) -> operands e [ a; b ] (function [ a; b ] -> Div (a, b) | _ -> assert false)
    | Rem (a, b) -> operands e [ a; b ] (function [ a; b ] -> Rem (a, b) | _ -> assert false)
    | Field (x, n, m, _fp) -> same (Field (go x, n, m, _fp))
    | Deref x -> same (Deref (go x))
    | Ref x -> same (Ref (go x))
    | Coerce (x, r) -> same (Coerce (go x, r))
    | Do xs -> same (Do (List.map go xs))
    | Lambda (ps, b) -> same (Lambda (ps, go b))
    | Let (bs, b) -> same (Let (List.map (fun (p, x) -> (p, go x)) bs, go b))
    | LetQ q -> same (LetQ { q with binds = List.map (fun (p, x, r) -> (p, go x, r)) q.binds; body = go q.body })
    | Letrec (fs, b) -> same (Letrec (List.map (fun (n, ps, ls, x) -> (n, ps, ls, go x)) fs, go b))
    | If (a, b, c) -> same (If (go a, go b, go c))
    | Match (s, cls) -> same (Match (go s, List.map (fun c -> { c with guard = Option.map go c.guard; body = go c.body }) cls))
    | RuntimeCheck (l, p, k) -> same (RuntimeCheck (l, go p, go k))
    (* each branch and the body are normalised on their own: a branch's subterm is never hoisted out
       of its thunk (it would run on the calling domain); the pool is an initialiser, bound once by Emit *)
    | Parallel { pool; binds; body } ->
        same (Parallel { pool = go pool; binds = List.map (fun (n, x) -> (n, go x)) binds; body = go body })
    | Unsafe (x, r) -> same (Unsafe (go x, r))
  in
  go e
