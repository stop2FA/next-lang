(* Unification API (03 §4.3, §6.1). The implementation lives in [Ty], which
   owns the representation and every operation on it; this module is the
   stable façade used by the checker. Orientation is (expected, actual). *)

exception Mismatch = Ty.Mismatch
exception Occurs = Ty.Occurs
exception Row_payload_mismatch = Ty.Row_payload_mismatch

let unify = Ty.unify
let subsumes_row = Ty.subsumes_row
let expand = Ty.expand
