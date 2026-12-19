(import Io (ocaml "io.nli"))

(fn env-line ((name : string)) : string
  (match (Io.getenv name)
    ((Ok v) (String.concat "" ["getenv: Ok " v]))
    ((Error Not_found) "getenv: Error Not_found")))

(fn int-line ((s : string)) : string
  (match (Io.to-int s)
    ((Ok n) (String.concat "" ["to-int " s ": Ok " (Int.to_string n)]))
    ((Error (Failure m)) (String.concat "" ["to-int " s ": Error Failure " m]))))

(fn unlink-line ((p : string)) : string
  (match (Io.unlink p)
    ((Ok _) "unlink: Ok")
    ((Error (Unix_error e f a)) (String.concat "" ["unlink: Error Unix_error " e "; " f "; " a]))))

(fn main ((env : Eio.env)) : unit
  (let ((out (Eio.Stdenv.stdout env)))
    (Eio.Flow.copy_string
      (String.concat "\n"
        [(env-line "NL_E2E_CATCH_ROWS_UNSET_7Q") (int-line "42") (int-line "x") (unlink-line "no-such-file-catch-rows") ""])
      out)))
