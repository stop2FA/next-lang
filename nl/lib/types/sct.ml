(* Size-change termination (Lee-Jones-Ben-Amram 2001).
   A graph records, for one call chain f -> g, which parameters of f flow
   (possibly strictly smaller) into which parameters of g.  We close the set
   of graphs under composition with a FIFO worklist; graph identity is
   (from_fn, to_fn, normalized arcs), and a revisited graph only unions its
   sites.  Each discovered graph is composed with the base graphs only (on
   both sides), which still generates every composite.  Each graph is checked when taken off the worklist (= discovery
   order): if it is idempotent (g;g = g, same function at both ends) it must
   have a strict arc i->i, else it is the culprit.  The program terminates
   iff no culprit exists.  Exceeding max_graphs gives `Too_complex. *)

type arc = { src : int; dst : int; strict : bool }
type graph = { from_fn : int; to_fn : int; arcs : arc list; sites : int list }

(* sort by (src,dst); merge duplicates, strict if any is strict *)
let norm_arcs arcs =
  let arcs = List.sort (fun a b -> compare (a.src, a.dst, not a.strict) (b.src, b.dst, not b.strict)) arcs in
  let rec go = function
    | a :: b :: r when a.src = b.src && a.dst = b.dst -> go ({ a with strict = a.strict || b.strict } :: r)
    | a :: r -> a :: go r
    | [] -> [] in
  go arcs

let compose g1 g2 =
  if g1.to_fn <> g2.from_fn then None
  else
    let arcs =
      List.concat_map (fun a ->
        List.filter_map (fun b ->
          if a.dst = b.src then Some { src = a.src; dst = b.dst; strict = a.strict || b.strict } else None)
          g2.arcs) g1.arcs in
    Some { from_fn = g1.from_fn; to_fn = g2.to_fn; arcs = norm_arcs arcs;
           sites = List.sort_uniq compare (g1.sites @ g2.sites) }

let idempotent g =
  g.from_fn = g.to_fn
  && (match compose g g with Some h -> h.arcs = g.arcs | None -> false)

let has_strict_loop g = List.exists (fun a -> a.src = a.dst && a.strict) g.arcs

exception Too_many

let terminates ~max_graphs gs =
  let tbl : (int * int * arc list, int list ref) Hashtbl.t = Hashtbl.create 64 in
  let queue = Queue.create () in
  let add g =
    let g = { g with arcs = norm_arcs g.arcs; sites = List.sort_uniq compare g.sites } in
    let key = (g.from_fn, g.to_fn, g.arcs) in
    match Hashtbl.find_opt tbl key with
    | Some s -> s := List.sort_uniq compare (!s @ g.sites)
    | None ->
      if Hashtbl.length tbl >= max_graphs then raise Too_many;
      Hashtbl.add tbl key (ref g.sites);
      Queue.add key queue in
  let current ((f, t, arcs) as key) = { from_fn = f; to_fn = t; arcs; sites = !(Hashtbl.find tbl key) } in
  try
    List.iter add gs;
    (* Every graph of the closure is a product b1;...;bn of base graphs, so extending each
       discovered graph by the base graphs (both sides) reaches all of them: O(N * |base|)
       compositions for a closure of N graphs, not O(N^2) against everything found so far. *)
    let base = Hashtbl.fold (fun key _ acc -> key :: acc) tbl [] |> List.sort compare |> List.map current in
    let culprit = ref None in
    while !culprit = None && not (Queue.is_empty queue) do
      let g = current (Queue.pop queue) in
      if idempotent g && not (has_strict_loop g) then culprit := Some g
      else
        List.iter (fun b ->
          Option.iter add (compose g b);
          Option.iter add (compose b g)) base
    done;
    match !culprit with Some g -> Error (`Culprit g) | None -> Ok ()
  with Too_many -> Error `Too_complex
