(sig M
  (val f : (-> Eio.mgr (result string Eio.Process.failure))))

(fn f ((m : Eio.mgr)) : (result string Eio.Process.failure) (Eio.Process.capture m ["true"]))
