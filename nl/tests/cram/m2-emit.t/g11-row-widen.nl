(fn fa ((n : int)) : (result int (| A)) (if (> n 0) (Ok n) (Error A)))

(fn fb ((n : int)) : (result int (| B)) (if (> n 1) (Ok n) (Error B)))

(fn both ((n : int)) : (result int (| A B))
  (let? ((x (fa n)) (y (fb x))) (Ok (+ x y))))

(fn only-b ((n : int)) : (result int (| B))
  (match (both n) ((Ok v) (Ok v)) ((Error A) (Ok 0)) ((Error e) (Error e))))
