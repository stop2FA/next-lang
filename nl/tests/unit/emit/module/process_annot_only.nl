(sig M
  (val g : (-> string bool)))

(fn ok? ((r : (result string Eio.Process.failure))) : bool (match r ((Ok _) true) ((Error _) false)))

(fn g ((s : string)) : bool (ok? (Ok s)))
