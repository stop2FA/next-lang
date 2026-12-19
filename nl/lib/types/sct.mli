(** Size-change termination (Lee-Jones-Ben-Amram), pure data, no compiler deps. *)

type arc = { src : int; dst : int; strict : bool }
(** caller parameter [src] to callee parameter [dst]; [strict] = strictly smaller *)

type graph = { from_fn : int; to_fn : int; arcs : arc list; sites : int list }
(** [sites]: call ids that produced the graph *)

val compose : graph -> graph -> graph option
(** [compose g1 g2] for [g1 : f->g], [g2 : g->h] gives [f->h]; [None] if
    [g1.to_fn <> g2.from_fn]. Arcs are sorted and deduplicated, keeping strict. *)

val terminates :
  max_graphs:int -> graph list -> (unit, [ `Culprit of graph | `Too_complex ]) result
(** Closure under [compose]; [Error (`Culprit g)] for the first idempotent
    [g] (discovery order) lacking a strict [i->i] arc. *)
