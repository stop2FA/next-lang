(defmacro swap!
  :usage "(swap! a:expr b:expr)"
  ((_ a b) (let ((tmp (deref a))) (do (set! a (deref b)) (set! b tmp)))))

(fn go () : unit
  (let ((tmp (ref 1)) (other (ref 2)))
    (swap! tmp other)))
