(import Z (ocaml "zarith.nli"))

(import Sqlite3 (ocaml "sqlite3.nli"))

(type nat
  {v : int | (<= 0 v)})

(fn prod-range ((lo : nat) (hi : {h : int | (<= lo h)})) : Z.t
  (decreases (- hi lo))
  (if (= lo hi) (Z.of_int lo) (Z.mul (Z.of_int lo) (prod-range (+ lo 1) hi))))

(fn fact-par ((pool : Par.pool) (n : {n : int | (<= 2 n)})) : Z.t
  (parallel pool (lo (prod-range 1 (/ n 2))) (hi (prod-range (+ (/ n 2) 1) n)) (Z.mul lo hi)))

(fn peek ((pool : Par.pool) (r : (ref int))) : (Par.promise int)
  (let ((y (unsafe_sendable r "r is written only before the spawn")))
    (Par.spawn pool (lambda ((u : unit)) (deref y)))))
