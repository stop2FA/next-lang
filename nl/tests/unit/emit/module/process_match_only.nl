(sig M
  (val describe : (-> string string)))

(fn why ((r : (result string Eio.Process.failure))) : string
  (match r
    ((Ok s) s)
    ((Error (Eio.Process.Missing m)) m)
    ((Error (Eio.Process.Failed _ o e)) (^ o e))
    ((Error (Eio.Process.Signaled _ o e)) (^ o e))
    ((Error (Eio.Process.Not-run t)) t)))

(fn describe ((s : string)) : string (why (Ok s)))
