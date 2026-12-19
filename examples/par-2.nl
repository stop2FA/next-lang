(fn count-evens ((pool : Par.pool) (xs : (iarray int))) : int
  (let ((c (Atomic.make 0)))
    (do
      (Par.for pool
        0
        (Iarray.length xs)
        (lambda (i) (when (= (mod (Iarray.get! xs i) 2) 0) (Atomic.incr c))))
      (Atomic.get c))))

(test-io "count-evens counts the even elements"
  (lambda ((env : Eio.env))
    (=
      (Par.with_pool env
        2
        (lambda ((pool : Par.pool)) (count-evens pool (Iarray.of_list [1 2 3 4 6]))))
      3)))

(test-io "count-evens of an empty iarray is 0"
  (lambda ((env : Eio.env))
    (= (Par.with_pool env 2 (lambda ((pool : Par.pool)) (count-evens pool (Iarray.of_list []))))
      0)))
