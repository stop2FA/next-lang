(import Stdlib.Sys (ocaml "sys.nli"))

(type st (| Open Sent Archived))
(type wire (record (a : int) (b : int)) (derive yojson))

(fn argv-bad ((s : string)) : (list string) ["sh" "-c" s])
(fn argv-ok ((s : string)) : (list string) (lint-allow shell-argv "fixture") ["sh" "-c" s])

(val key-bad : string "sk_live_xxxx-xxxx-xxxx-xxxx-xxxx")
(val key-ok : string (lint-allow secret-literal "fixture") "sk_live_xxxx-xxxx-xxxx-xxxx-xxxx")

(fn port-bad ((s : string)) : int (Option.value (Int.of_string? s) 0))
(fn port-ok ((s : string)) : int (lint-allow default-on-parse-failure "fixture") (Option.value (Int.of_string? s) 0))

(val cfg-bad : string (Option.value (Stdlib.Sys.getenv "NL_E2E_LINTS") ""))
(val cfg-ok : string (lint-allow catch-discarded-at-init "fixture") (Option.value (Stdlib.Sys.getenv "NL_E2E_LINTS") ""))

(fn nums-bad ((xs : (list string))) : (list int)
  (List.filter_map (lambda ((s : string)) (match (Int.of_string? s) ((Some n) (Some n)) (None None))) xs))
(fn nums-ok ((xs : (list string))) : (list int) (lint-allow silent-drop "fixture")
  (List.filter_map (lambda ((s : string)) (match (Int.of_string? s) ((Some n) (Some n)) (None None))) xs))

(fn guard-bad ((s : string)) : bool (String.ends_with? s ""))
(fn guard-ok ((s : string)) : bool (lint-allow vacuous-guard "fixture") (String.ends_with? s ""))

(fn sent-bad ((s : st)) : bool (= s Sent))
(fn sent-ok ((s : st)) : bool (lint-allow variant-eq "fixture") (= s Sent))

(fn feq ((x : float) (y : float)) : bool (= x y))
(fn near ((x : float) (y : float)) : bool (< (Float.abs (-. x y)) 0.001))
(fn label ((s : st)) : string (match s (Open "open") (_ "other")))
(fn anon ((user-id : int)) : bool (= user-id 0))
(fn first ((w : wire)) : int (. w a))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string "ok\n" (Eio.Stdenv.stdout env)))
