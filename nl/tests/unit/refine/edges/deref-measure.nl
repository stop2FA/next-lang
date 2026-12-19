(type t (record (r : (ref int))))
(measure pos ((c : t)) : int (match c ({r} (deref r))))
