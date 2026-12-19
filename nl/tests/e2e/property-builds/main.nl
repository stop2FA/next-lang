(type point (record (x : int) (y : int)) (derive gen sexp show))

(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive show gen))

(fn double ((n : int)) : int (* 2 n))

(test "double" (= (double 2) 4))

(property "double is even" ((n Gen.small-int))
  (= (mod (double n) 2) 0))

(property "pairs" ((n Gen.small-int) (p gen-point))
  (or (< n 0) (= (+ n (. p x)) (+ (. p x) n))))

(property "nested derived show" ((t (gen-tree gen-point))) true)

(property "parametric derived show" ((t (gen-tree Gen.int))) true)

(module Shapes
  (type kind (| Round Square) (derive show gen))
  (property "kind is total" ((k gen-kind)) (match k (Round true) (Square true)))
  (module Inner
    (type tag (| Tag) (derive sexp gen))
    (property "inner" ((t gen-tag) (k gen-kind)) true)))

(test-io "stdout"
  (lambda ((env : Eio.env))
    (do (Eio.Flow.copy_string "" (Eio.Stdenv.stdout env))
        true)))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string "ok\n" (Eio.Stdenv.stdout env)))
