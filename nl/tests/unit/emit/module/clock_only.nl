(sig M
  (val now : (-> Eio.clock float)))

(fn now ((c : Eio.clock)) : float (Eio.Time.now c))
