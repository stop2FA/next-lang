(import Server_stub (ocaml "nli/server_stub.nli"))

(val cache : (mutex (Bounded.Cache.t Req.text Html.t))
  (Mutex.new
    (lambda (())
      (Bounded.Cache.make ~cap:
        64
        ~weight:
        (lambda (h) (String.length (Html.to-string h)))
        ~max_weight:
        524288
        ~ttl_ms:
        3600000
        ()))))

(val renders : (atomic int)
  (Atomic.make 0))

(fn render ((path : Req.text)) : Html.t
  (let ((_ (Atomic.incr renders)))
    (Html.concat
      [(Html.text "page ")
       (Html.of-req path)
       (Html.text " (render ")
       (Html.text (Int.to_string (Atomic.get renders)))
       (Html.text ")")])))

(fn handle ((now : Bounded.stamp) (path : Req.text)) : Html.t
  (lint-allow split-critical-section
    "render outside the lock, a duplicate render on a race is accepted; Mutex.swap_lock if one section must see the other")
  (match (Mutex.with_lock cache (lambda (c) (Bounded.Cache.find? c ~now path)))
    ((Some h) h)
    (None (let ((h (render path))
                (_ (Mutex.with_lock cache (lambda (c) (Bounded.Cache.add c ~now path h)))))
            h))))

(fn main ((env : Eio.env)) : unit
  (Server_stub.run handle))
