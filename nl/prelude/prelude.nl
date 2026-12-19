(defmacro when
  :usage "(when test:expr body:expr rest:expr ...)"
  ((_ test body rest ...) (if test (do body rest ...) ())))

(defmacro unless
  :usage "(unless test:expr body:expr rest:expr ...)"
  ((_ test body rest ...) (if test () (do body rest ...))))

(defmacro cond
  :usage "(cond (test:expr e:expr) ... (else d:expr))"
  :literals (else)
  ((_ (else d)) d)
  ((_ (t e) rest ...) (if t e (cond rest ...))))

(defmacro ->
  :usage "(-> x step rest ...)"
  ((_ x) x)
  ((_ x (f arg ...) rest ...) (-> (f x arg ...) rest ...))
  ((_ x f:ident rest ...) (-> (f x) rest ...)))

(defmacro ->>
  :usage "(->> x step rest ...)"
  ((_ x) x)
  ((_ x (f a ...) rest ...) (->> (f a ... x) rest ...))
  ((_ x f:ident rest ...) (->> (f x) rest ...)))

(defmacro fail
  :usage "(fail C a ...)"
  ((_ c) (Error c))
  ((_ c a ...) (Error (c a ...))))
