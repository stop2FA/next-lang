(fn show ((r : (result string Eio.Process.failure))) : string
  (match r
    ((Ok s) (^ "ok " (Int.to_string (String.length s))))
    ((Error (Eio.Process.Missing m)) (^ "missing " m))
    ((Error (Eio.Process.Failed c o e)) (String.concat " " ["failed" (Int.to_string c) o e]))
    ((Error (Eio.Process.Signaled c o e)) (String.concat " " ["signaled" (Int.to_string c) o e]))
    ((Error (Eio.Process.Not-run m)) (^ "not-run " m))))

(fn fds ((fs : Eio.path)) : int
  (match (Eio.Path.read-dir (Eio.Path.join fs "/proc/self/fd"))
    ((Ok l) (List.length l))
    ((Error _) -1)))

(fn main ((env : Eio.env)) : unit
  (let ((mgr (Eio.Stdenv.process-mgr env))
        (fs (Eio.Stdenv.fs env))
        (before (fds fs))
        (rs (List.init 1000 (lambda ((i : int)) (show (Eio.Process.capture mgr ["sh" "-c" "printf hi; printf x >&2; exit 1"])))))
        (after (fds fs)))
    (Eio.Flow.copy_string
      (String.concat "" [(String.concat "," (List.sort_uniq String.compare rs)) (if (= before after) " no fd leaked" " fds leaked") "\n"])
      (Eio.Stdenv.stdout env))))
