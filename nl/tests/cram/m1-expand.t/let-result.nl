(defmacro let-result
  :usage "(let-result ((x:ident e:expr) ...) body:expr)"
  ((_ () body) body)
  ((_ ((x e) rest ...) body)
   (match e
     ((Ok x)      (let-result (rest ...) body))
     ((Error err) (Error err)))))

(fn sum ((s : string) (t : string)) : (result int string)
  (let-result ((a (parse s)) (b (parse t))) (Ok (+ a b))))
