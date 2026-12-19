(* [Nl_rt.Quota]: an atomic refined counter. [spend q n] takes [n] units from the
   [limit] atomically (a compare-and-set loop on the units left): [Spent] iff all [n] were left, else
   [Exhausted] and nothing is taken. A negative [n] counts as 0. Stdlib-only (Stdlib.Atomic, so it also
   compiles under melange), every Stdlib module named as [Stdlib.X], no comment inside a definition: each
   definition is a Rt_inline entry, copied verbatim. *)

type t = { limit : int; left : int Stdlib.Atomic.t } [@@warning "-69"]

type spent = Spent | Exhausted [@@warning "-37"]

let make ~(limit : int) : t =
  if limit <= 0 then Stdlib.invalid_arg "Quota.make" else { limit; left = Stdlib.Atomic.make limit }

let spend (q : t) (n : int) : spent =
  let n = Stdlib.max 0 n in
  let rec go () =
    let l = Stdlib.Atomic.get q.left in
    if n > l then Exhausted else if Stdlib.Atomic.compare_and_set q.left l (l - n) then Spent else go ()
  in
  go ()

let remaining (q : t) : int = Stdlib.Atomic.get q.left

let limit (q : t) : int = q.limit

let reset (q : t) : unit = Stdlib.Atomic.set q.left q.limit
