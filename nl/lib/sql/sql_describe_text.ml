(* the describe column lists (see the .mli) *)

let pg_columns cols = if cols = "" then [] else String.split_on_char '\031' cols

let bracketed s =
  let n = String.length s in
  let rec name i b acc =
    if i >= n then List.rev acc
    else if s.[i] = ']' then
      if i + 1 < n && s.[i + 1] = ']' then (Buffer.add_char b ']'; name (i + 2) b acc)
      else start (i + 1) (Buffer.contents b :: acc)
    else (Buffer.add_char b s.[i]; name (i + 1) b acc)
  and start i acc = if i < n && s.[i] = '[' then name (i + 1) (Buffer.create 16) acc else List.rev acc in
  start 0 []
