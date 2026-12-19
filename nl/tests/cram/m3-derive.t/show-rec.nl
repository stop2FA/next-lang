(type expr (| (Num int) (Add expr expr) (Let binding expr)) (derive show)
  (and binding (record (name : string) (value : expr))))

(type ids (list int) (derive show))

(type pair (record (p : (tuple int string)) (o : (option char))) (derive show))
