(fn parse ((s : string)) : (result int string)
  (match (Int.of_string? s) ((Some n) (Ok n)) (None (Error s))))

(fn add3 ((a : string) (b : string) (c : string)) : (result int string)
  (let? ((x (parse a)) (y (parse b)) (z (parse c))) (Ok (+ x (+ y z)))))
