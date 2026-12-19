(require zarith)
(import Z (ocaml "zarith.nli"))

(type nat {v : int | (<= 0 v)})

(fn prod-range ((lo : nat) (hi : {h : int | (<= lo h)})) : Z.t
  (decreases (- hi lo))
  (if (= lo hi)
      (Z.of_int lo)
      (Z.mul (Z.of_int lo) (prod-range (+ lo 1) hi))))

(fn fact-par ((pool : Par.pool) (n : {n : int | (<= 2 n)})) : Z.t
  (parallel pool
    (lo (prod-range 1 (/ n 2)))
    (hi (prod-range (+ (/ n 2) 1) n))
    (Z.mul lo hi)))

(fn main ((env : Eio.env)) : unit
  (let ((s (Par.with_pool env 2
             (lambda ((pool : Par.pool))
               (Z.to_string (fact-par pool 25))))))
    (Eio.Flow.copy_string s (Eio.Stdenv.stdout env))))
