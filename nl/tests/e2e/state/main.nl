(fn say ((env : Eio.env) (s : string)) : unit
  (Eio.Flow.copy_string (^ s "\n") (Eio.Stdenv.stdout env)))

(fn hit ((r : (option int))) : string
  (match r ((Some v) (^ "hit " (Int.to_string v))) (None "miss")))

(fn stored ((a : Bounded.added)) : string
  (match a (Bounded.Stored "stored") (Bounded.Too-heavy "too-heavy")))

(fn pushed ((p : Bounded.pushed)) : string
  (match p (Bounded.Pushed "pushed") (Bounded.Full "full")))

(fn opt ((r : (option int))) : string
  (match r ((Some v) (Int.to_string v)) (None "none")))

(fn cache-lines ((at : (-> int Bounded.stamp))) : (list string)
  (let ((c (Bounded.Cache.make ~cap:3 ~ttl_ms:100 ())))
    (let ((l1 (stored (Bounded.Cache.add c ~now:(at 0) "a" 1)))
          (l2 (stored (Bounded.Cache.add c ~now:(at 10) "b" 2)))
          (l3 (stored (Bounded.Cache.add c ~now:(at 20) "c" 3)))
          (l4 (^ "length " (Int.to_string (Bounded.Cache.length c))))
          (l5 (^ "find a@30 " (hit (Bounded.Cache.find? c ~now:(at 30) "a"))))
          (l6 (stored (Bounded.Cache.add c ~now:(at 40) "d" 4)))
          (l7 (^ "find b@41 " (hit (Bounded.Cache.find? c ~now:(at 41) "b"))))
          (l8 (^ "find c@50 " (hit (Bounded.Cache.find? c ~now:(at 50) "c"))))
          (l9 (^ "find a@105 " (hit (Bounded.Cache.find? c ~now:(at 105) "a"))))
          (l10 (^ "length " (Int.to_string (Bounded.Cache.length c))))
          (l11 (^ "find d@139 " (hit (Bounded.Cache.find? c ~now:(at 139) "d"))))
          (l12 (do (Bounded.Cache.sweep c ~now:(at 130)) (^ "length after sweep@130 " (Int.to_string (Bounded.Cache.length c)))))
          (l13 (^ "find d@140 " (hit (Bounded.Cache.find? c ~now:(at 140) "d"))))
          (l14 (^ "length " (Int.to_string (Bounded.Cache.length c)))))
      [l1 l2 l3 l4 l5 l6 l7 l8 l9 l10 l11 l12 l13 l14])))

(fn weight-lines ((at : (-> int Bounded.stamp))) : (list string)
  (let ((c (Bounded.Cache.make ~cap:10 ~weight:String.length ~max_weight:8 ())))
    (let ((l1 (stored (Bounded.Cache.add c ~now:(at 0) "x" "abc")))
          (l2 (stored (Bounded.Cache.add c ~now:(at 0) "y" "defg")))
          (l3 (^ "weight " (Int.to_string (Bounded.Cache.weight c))))
          (l4 (stored (Bounded.Cache.add c ~now:(at 0) "z" "hi")))
          (l5 (String.concat "" ["length " (Int.to_string (Bounded.Cache.length c)) " weight " (Int.to_string (Bounded.Cache.weight c))]))
          (l6 (stored (Bounded.Cache.add c ~now:(at 0) "w" "123456789")))
          (l7 (String.concat "" ["length " (Int.to_string (Bounded.Cache.length c)) " weight " (Int.to_string (Bounded.Cache.weight c))])))
      [l1 l2 l3 l4 l5 l6 l7])))

(fn fifo-line ((at : (-> int Bounded.stamp))) : string
  (let ((c (Bounded.Cache.make ~cap:2 ~policy:Bounded.Fifo ())))
    (let ((_ (Bounded.Cache.add c ~now:(at 0) "a" 1))
          (_ (Bounded.Cache.add c ~now:(at 0) "b" 2))
          (_ (Bounded.Cache.find? c ~now:(at 0) "a"))
          (_ (Bounded.Cache.add c ~now:(at 0) "c" 3)))
      (String.concat "" ["fifo find a " (hit (Bounded.Cache.find? c ~now:(at 0) "a")) ", find b " (hit (Bounded.Cache.find? c ~now:(at 0) "b"))]))))

(fn queue-lines (()) : (list string)
  (let ((q (Bounded.Queue.make ~cap:2)))
    (let ((l1 (pushed (Bounded.Queue.push q 1)))
          (l2 (pushed (Bounded.Queue.push q 2)))
          (l3 (pushed (Bounded.Queue.push q 3)))
          (l4 (^ "length " (Int.to_string (Bounded.Queue.length q))))
          (l5 (^ "pop " (opt (Bounded.Queue.pop? q))))
          (l6 (pushed (Bounded.Queue.push q 3)))
          (l7 (^ "pop " (opt (Bounded.Queue.pop? q))))
          (l8 (^ "pop " (opt (Bounded.Queue.pop? q))))
          (l9 (^ "pop " (opt (Bounded.Queue.pop? q)))))
      [l1 l2 l3 l4 l5 l6 l7 l8 l9])))

(fn producer ((q : (Stream.t int)) (a : int) (b : int)) : (-> unit unit)
  (lambda ((u : unit))
    (let ((_ (Stream.try-add? q a)) (_ (Stream.try-add? q b))) ())))

(fn drain ((q : (Stream.t int)) (left : int)) : (list int)
  (decreases left)
  (if (<= left 0)
    []
    (match (Stream.try-take? q)
      ((Some v) (:: v (drain q (- left 1))))
      (None []))))

(fn main ((env : Eio.env)) : unit
  (let ((base (Eio.Mono.now (Eio.Stdenv.mono-clock env)))
        (at (lambda ((ms : int)) (Eio.Mono.to-stamp (Eio.Mono.add base (Duration.of-ms ms)))))
        (q (Stream.make 4)))
    (do (List.iter (say env) (cache-lines at))
        (List.iter (say env) (weight-lines at))
        (say env (fifo-line at))
        (List.iter (say env) (queue-lines ()))
        (Eio.Fiber.all [(producer q 10 11) (producer q 20 21)])
        (say env (^ "length " (Int.to_string (Stream.length q))))
        (say env (^ "add 99 " (if (Stream.try-add? q 99) "queued" "busy")))
        (say env (^ "drained " (String.concat " " (List.map Int.to_string (List.sort Int.compare (drain q (Stream.length q)))))))
        (say env (^ "length " (Int.to_string (Stream.length q))))
        (say env (^ "add 99 " (if (Stream.try-add? q 99) "queued" "busy")))
        (say env (^ "length " (Int.to_string (Stream.length q)))))))
