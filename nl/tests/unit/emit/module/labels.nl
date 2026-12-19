(sig M
  (val matches : (-> (~a : string) (~b : string) bool))
  (val accept : (-> (~source : string) string bool))
  (val count : (-> (~n : int) int))
  (val twice : (-> int int))
  (val len : (-> (~xs : (list a)) int))
  (val anon : (-> (~k : int) unit int))
  (val lam-unit : (-> int int)))

(fn matches ((~a : string) (~b : string)) : bool (= (String.lowercase_ascii a) (String.lowercase_ascii b)))

(fn accept ((~source : string) (translated : string)) : bool (and (matches source "en") (not (= translated ""))))

(fn count ((~n : int)) : int (decreases n) (if (<= n 0) 0 (+ 1 (count (- n 1)))))

(fn twice ((k : int)) : int (+ k (+ (count 2) (len [1 2 3]))))

(fn len ((~xs : (list a))) : int (match xs ([] 0) ((:: _ t) (+ 1 (len t)))))

(fn anon ((~k : int) ()) : int k)

(fn lam-unit ((z : int)) : int
  (let ((g (lambda ((~x : int) ()) x)))
    (letrec ((go ((~xs : (list int)) ()) (match xs ([] 0) ((:: _ t) (go ~xs:t ())))))
      (+ z (+ (g ~x:1 ()) (go ~xs:[1 2] ()))))))
