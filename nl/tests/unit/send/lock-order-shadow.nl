(fn g ((_ : unit)) : int
  (let ((m (Mutex.new ~level:10 (lambda ((_ : unit)) 1))))
    (Mutex.with_lock m (lambda (x) x))))
(fn h ((_ : unit)) : int
  (let ((m (Mutex.new ~level:20 (lambda ((_ : unit)) 1))))
    (Mutex.with_lock m (lambda (x) x))))
(fn f ((_ : unit)) : int
  (let ((m (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))
        (k (Mutex.new ~level:10 (lambda ((_ : unit)) 2))))
    (Mutex.with_lock m (lambda (x) (Mutex.with_lock k (lambda (y) y))))))
