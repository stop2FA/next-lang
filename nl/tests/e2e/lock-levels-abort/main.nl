(fn nest ((a : (mutex int)) (b : (mutex int))) : int
  (lint-allow nested-lock "demonstrates the runtime check")
  (Mutex.with_lock a (lambda (x) (+ x (Mutex.with_lock b (lambda (y) y))))))

(fn main ((env : Eio.env)) : unit
  (let ((a (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))
        (b (Mutex.new ~level:10 (lambda ((_ : unit)) 2))))
    (Eio.Flow.copy_string (Int.to_string (nest a b)) (Eio.Stdenv.stdout env))))
