(defmacro aif
  :usage "(aif c:expr then:expr else:expr)"
  ((_ c then else) (let ((it c)) (if it then else))))

(fn pick () : int
  (aif (find 1) (use it) 0))
