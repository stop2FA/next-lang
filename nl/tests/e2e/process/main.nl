(fn show ((r : (result string Eio.Process.failure))) : string
  (match r
    ((Ok s) (^ "Ok " s))
    ((Error (Eio.Process.Missing n)) (^ "Missing " n))
    ((Error (Eio.Process.Failed c o e)) (^ "Failed " (^ (Int.to_string c) (^ " " (^ o (^ "|" e))))))
    ((Error (Eio.Process.Signaled n o e)) (^ "Signaled " (^ (Int.to_string n) (^ " " (^ o (^ "|" e))))))
    ((Error (Eio.Process.Not-run t)) (^ "Not-run " t))))

(fn main ((env : Eio.env)) : unit
  (let ((m (Eio.Stdenv.process-mgr env))
        (out (Eio.Stdenv.stdout env))
        (s (Eio.Semaphore.make 1)))
    (let ((l1 (show (Eio.Process.capture m ["sh" "-c" "echo out; echo err >&2; exit 3"])))
          (l2 (show (Eio.Process.capture m ["echo" "-n" "hi"])))
          (l3 (show (Eio.Process.capture m ["nl-no-such-program" "x"])))
          (l4 (match (Eio.Process.run m ["true"]) ((Ok _) "run Ok") ((Error _) "run Error")))
          (l5 (match (Eio.Process.read m ["sh" "-c" "echo o; echo e >&2"]) ((Ok o) (^ "read " o)) ((Error e) e)))
          (l7 (show (Eio.Process.capture m ["timeout" "0.2" "sleep" "5"])))
          (l8 (show (Eio.Process.capture m ["sh" "-c" "printf o; kill -9 $$"])))
          (l6 (if (= (Eio.Semaphore.with-acquire s (lambda ((u : unit)) 7)) 7) "acquired 7" "bad")))
      (Eio.Flow.copy_string (String.concat "\n" [l1 l2 l3 l4 l5 l6 l7 l8 ""]) out))))
