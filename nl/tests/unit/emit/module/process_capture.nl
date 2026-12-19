(sig M
  (type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string))) (Unavailable string)))
  (val classify : (-> Eio.mgr (list string) outcome)))

(type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string))) (Unavailable string)))

(fn classify ((m : Eio.mgr) (args : (list string))) : outcome
  (match (Eio.Process.capture m args)
    ((Ok s) (Output s))
    ((Error (Eio.Process.Missing p)) (Unavailable p))
    ((Error (Eio.Process.Failed _ o e)) (Rejected {stdout o stderr e}))
    ((Error (Eio.Process.Signaled _ o e)) (Rejected {stdout o stderr e}))
    ((Error (Eio.Process.Not-run t)) (Unavailable t))))
