type pos = { off : int; line : int; col : int }
type span = { file : string; start : pos; stop : pos }

let dummy_pos = { off = 0; line = 1; col = 1 }
let dummy = { file = "<none>"; start = dummy_pos; stop = dummy_pos }

let merge a b =
  let start = if a.start.off <= b.start.off then a.start else b.start in
  let stop = if a.stop.off >= b.stop.off then a.stop else b.stop in
  { file = a.file; start; stop }
