(* Order of top-level items within one module scope (03 §2.1, 11).

   The single ordering rule: items are checked and emitted in SOURCE order, except that an SCC of
   [fn]s (Tarjan over the call graph among the scope's fns) is placed at the position of its first
   member, and a fn group that a placed group calls is placed just before it (callees first), so
   fn -> fn forward references are always legal. Every other forward reference (to a type,
   constructor, field, val or module declared later, including from a hoisted fn group) is rejected
   by the checker as `type/unbound` "declared later" (Infer): the checker registers non-fn items
   only when it reaches them in this order, so such a lookup fails.

   `(open M)` is positional (03 §4.5), so it is a barrier: the items are split into segments at
   every `Open`, and SCC detection and hoisting happen within a segment only. A call from a fn to a
   fn of a later segment is not an edge; the checker reports it (Infer, "declared after an (open)"). *)

open Ast

let rec pat_binders = function
  | PWild | PLit _ -> []
  | PVar i -> [ (i.name, i.mark) ]
  | PCtor (_, _, ps) | PList ps | PTuple ps -> List.concat_map pat_binders ps
  | PCons (a, b) -> pat_binders a @ pat_binders b
  | PRecord is -> List.map (fun (_, (i : ident)) -> (i.name, i.mark)) is
  | PAs (p, i) -> (i.name, i.mark) :: pat_binders p
  | POr (p :: _) -> pat_binders p
  | POr [] -> []
  | PAnnot (p, _) -> pat_binders p

let key (i : ident) = (i.name, i.mark)

(* Module-level unqualified value references of [e]. Locals are matched by (name, mark), as Env
   does: a marked identifier with no local binder of that mark resolves at module level by name. *)
let refs (e : expr) : (string list * string * expr) list =
  let rec go bound acc (e : expr) =
    let f = go bound in
    match e.e with
    | EVar ([], id) -> if List.mem (key id) bound then acc else ([], id.name, e) :: acc
    | EVar (q, id) -> (q, id.name, e) :: acc
    | ELit _ | ETodo _ | EUnreachable -> acc
    | EAssert p | EAssume p -> ( match Core_parse.expr p with Ok pe -> f acc pe | Error _ -> acc)
    | ECtor (_, _, es) | EList es | ETuple es | EDo es -> List.fold_left f acc es
    | EApp (g, es) -> List.fold_left f (f acc g) es
    | ERecord fs -> List.fold_left (fun acc (_, x) -> f acc x) acc fs
    | EUpdate (r, fs) -> List.fold_left (fun acc (_, x) -> f acc x) (f acc r) fs
    | EField (r, _) | ELabel (_, r) | EAnnot (r, _) | EDeref r | ERef r | EUnsafeSendable (r, _) -> f acc r
    | ELambda (ps, _, b) -> go (List.map (fun (i, _) -> key i) ps @ bound) acc b
    | ELet (bs, b) | ELetQ (bs, b) ->
        let bound, acc =
          List.fold_left (fun (bound, acc) (p, x) -> (pat_binders p @ bound, go bound acc x)) (bound, acc) bs
        in
        go bound acc b
    | ELetrec (fs, b) ->
        let bound = List.map (fun (i, _, _, _) -> key i) fs @ bound in
        let acc = List.fold_left (fun acc (_, ps, _, x) -> go (List.map (fun (i, _) -> key i) ps @ bound) acc x) acc fs in
        go bound acc b
    | EIf (a, b, c) -> f (f (f acc a) b) c
    | EMatch (s, cls) ->
        List.fold_left
          (fun acc (c : clause) ->
            let bound = pat_binders c.cpat @ bound in
            let acc = match c.guard with Some g -> go bound acc g | None -> acc in
            go bound acc c.body)
          (f acc s) cls
    | ESet (a, b) -> f (f acc a) b
    | EParallel (p, bs, b) ->
        let acc = List.fold_left (fun acc (_, x) -> f acc x) (f acc p) bs in
        go (List.map (fun (i, _) -> key i) bs @ bound) acc b
  in
  List.rev (go [] [] e)

(* Module-level unqualified value references of [e]. *)
let free (e : expr) : string list =
  List.sort_uniq compare (List.filter_map (fun (q, n, _) -> if q = [] then Some n else None) (refs e))

(* Tarjan's SCCs over [n] nodes; components come out callees first, members sorted. *)
let sccs n (succ : int -> int list) =
  let index = Array.make n (-1) and low = Array.make n 0 and on = Array.make n false in
  let stack = ref [] and next = ref 0 and comps = ref [] in
  let rec visit v =
    index.(v) <- !next;
    low.(v) <- !next;
    incr next;
    stack := v :: !stack;
    on.(v) <- true;
    List.iter
      (fun w ->
        if index.(w) < 0 then (
          visit w;
          low.(v) <- min low.(v) low.(w))
        else if on.(w) then low.(v) <- min low.(v) index.(w))
      (succ v);
    if low.(v) = index.(v) then
      let rec pop acc =
        match !stack with
        | w :: rest ->
            stack := rest;
            on.(w) <- false;
            if w = v then w :: acc else pop (w :: acc)
        | [] -> acc
      in
      comps := List.sort compare (pop []) :: !comps
  in
  for v = 0 to n - 1 do if index.(v) < 0 then visit v done;
  List.rev !comps

(* One step of the plan. [Group] members and [anchor] are indices into the top list; [anchor] is
   the item whose source position the group takes. *)
type step = Item of int | Group of { members : int list; recursive : bool; anchor : int }

(* Segment number of each top: the number of [Open] items before it. *)
let segments (tops : top list) : int array =
  let seg = Array.make (List.length tops) 0 in
  List.iteri
    (fun i (t : top) -> if i + 1 < Array.length seg then seg.(i + 1) <- (seg.(i) + match t.t with Open _ -> 1 | _ -> 0))
    tops;
  seg

let plan (tops : top list) : step list =
  let tops = Array.of_list tops in
  let fn_tops =
    List.filter_map (fun i -> match tops.(i).t with Fn _ | Measure _ -> Some i | _ -> None) (List.init (Array.length tops) Fun.id)
  in
  let fns = Array.of_list fn_tops in
  let seg = segments (Array.to_list tops) in
  let nf = Array.length fns in
  let name_of i = match fn_view tops.(fns.(i)) with Some (name, _, _, _, _, _) -> name.name | None -> assert false in
  let index_of n =
    let r = ref None in
    for i = nf - 1 downto 0 do if name_of i = n then r := Some i done;
    !r
  in
  let succ =
    Array.init nf (fun i ->
        match fn_view tops.(fns.(i)) with
        | Some (_, params, _, _, attrs, body) ->
            (* the fn's own parameters shadow same-named fns: free over the fn as a lambda; the
               contract and measure predicates are read like asserts in the body (they run there) *)
            let preds = List.filter_map (function Requires s | Ensures s | Decreases s -> Some s | _ -> None) attrs in
            let body = { body with e = EDo (body :: List.map (fun s -> { body with e = EAssert s }) preds) } in
            let lam = { body with e = ELambda (List.map (fun (p, t) -> (p, Some t)) params, List.map (fun _ -> PNone) params, body) } in
            let here = seg.(fns.(i)) in
            List.sort_uniq compare
              (List.filter (fun j -> seg.(fns.(j)) <= here) (List.filter_map index_of (free lam)))
        | None -> [])
  in
  let comps = Array.of_list (sccs nf (fun i -> succ.(i))) in
  let comp_of = Array.make nf 0 in
  Array.iteri (fun c ms -> List.iter (fun i -> comp_of.(i) <- c) ms) comps;
  let placed = Array.make (Array.length comps) false in
  let out = ref [] in
  let rec place c anchor =
    if not placed.(c) then (
      placed.(c) <- true;
      let members = comps.(c) in
      List.iter (fun i -> List.iter (fun j -> if comp_of.(j) <> c then place comp_of.(j) anchor) succ.(i)) members;
      let recursive = List.length members > 1 || List.exists (fun i -> List.mem i succ.(i)) members in
      out := Group { members = List.map (fun i -> fns.(i)) members; recursive; anchor } :: !out)
  in
  let fn_index = Hashtbl.create 8 in
  Array.iteri (fun i t -> Hashtbl.replace fn_index t i) fns;
  Array.iteri
    (fun ti (t : top) ->
      match t.t with Fn _ | Measure _ -> place comp_of.(Hashtbl.find fn_index ti) ti | _ -> out := Item ti :: !out)
    tops;
  List.rev !out
