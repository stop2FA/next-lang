(fn get-or-create ((slot : (mutex (option int))) (make : (-> unit int))) : int
  (let ((seen (Mutex.with_lock slot (lambda (s) s))))
    (match seen
      ((Some c) c)
      (None (let ((c (make ())) (_ (Mutex.with_lock slot (lambda (s) c)))) c)))))
