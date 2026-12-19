(fn show-err ((e : Eio.Path.fs-error)) : string
  (match e
    (Eio.Path.No-entry "No-entry")
    (Eio.Path.Not-dir "Not-dir")
    ((Eio.Path.Denied m) (^ "Denied " m))
    ((Eio.Path.Outside m) (^ "Outside " m))
    ((Eio.Path.Errno m) (^ "Errno " m))
    ((Eio.Path.Unexpected m) (^ "Unexpected " m))))

(fn show-read ((r : (result (option string) Eio.Path.fs-error))) : string
  (match r
    ((Ok (Some s)) (^ "Some " s))
    ((Ok None) "End")
    ((Error e) (show-err e))))

(fn chunks ((src : Eio.source) (acc : (list string))) : (list string)
  (partial "reads until the file ends")
  (match (Eio.Flow.read-some src ~max:4)
    ((Ok (Some s)) (chunks src (:: s acc)))
    (r (List.rev (:: (show-read r) acc)))))

(fn with-open ((p : Eio.path) (k : (-> Eio.source string))) : string
  (Eio.Switch.run
    (lambda ((sw : Eio.sw))
      (match (Eio.Path.open-in sw p)
        ((Ok src) (k src))
        ((Error e) (^ "open: " (show-err e)))))))

(fn fds ((fs : Eio.path)) : int
  (match (Eio.Path.read-dir (Eio.Path.join fs "/proc/self/fd"))
    ((Ok l) (List.length l))
    ((Error _) -1)))

(fn main ((env : Eio.env)) : unit
  (partial "chunks reads to the end of a file")
  (let ((cwd (Eio.Stdenv.cwd env))
        (fs (Eio.Stdenv.fs env))
        (clock (Eio.Stdenv.clock env))
        (out (Eio.Stdenv.stdout env))
        (at (lambda ((n : string)) (Eio.Path.join cwd n)))
        (l1 (with-open (at "data") (lambda ((src : Eio.source)) (String.concat "|" (chunks src [])))))
        (l2 (with-open (at "data")
              (lambda ((src : Eio.source))
                (String.concat "|" [(show-read (Eio.Flow.read-exact src ~len:4)) (show-read (Eio.Flow.read-exact src ~len:4))
                                    (show-read (Eio.Flow.read-exact src ~len:4)) (show-read (Eio.Flow.read-exact src ~len:4))]))))
        (l3 (with-open (at "late") (lambda ((src : Eio.source)) (show-read (Eio.Flow.read-some src ~max:64)))))
        (before (fds fs))
        (l4 (match (Eio.Clock.with-timeout? clock (Duration.of-ms 300)
                     (lambda (()) (with-open (at "silent") (lambda ((src : Eio.source)) (show-read (Eio.Flow.read-some src ~max:64))))))
              ((Some s) (^ "read " s))
              (None "timed out")))
        (l5 (if (= (fds fs) before) "no fd leaked" "fd leaked"))
        (l6 (with-open (at "absent") (lambda ((src : Eio.source)) "opened")))
        (l7 (with-open (at "dir") (lambda ((src : Eio.source)) "opened")))
        (l8 (match (Eio.Clock.with-timeout? clock (Duration.of-ms 300)
                     (lambda (()) (with-open (at "none") (lambda ((src : Eio.source)) (show-read (Eio.Flow.read-some src ~max:64))))))
              ((Some s) (^ "no writer: read " s))
              (None "no writer: timed out")))
        (l9 (if (= (fds fs) before) "no fd leaked" "fd leaked")))
    (Eio.Flow.copy_string (String.concat "\n" [l1 l2 l3 l4 l5 l6 l7 l8 l9 ""]) out)))
