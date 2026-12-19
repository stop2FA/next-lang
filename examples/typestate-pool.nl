(import Pool (ocaml "nli/pool.nli"))

(fn with-conn ((p : Pool.pool) (k : (-> (Pool.conn Pool.out) (tuple (Pool.conn Pool.out) a)))) : a
  (match (k (Pool.acquire p))
    ((tuple c r) (do (if (Pool.healthy c) (Pool.release p c) (Pool.discard p c)) r))))

(fn names ((p : Pool.pool)) : (result (list string) string)
  (with-conn p
    (lambda ((c : (Pool.conn Pool.out)))
      (let ((r (Pool.query c "select name from users order by id")))
        (tuple c (Result.map_error Pool.err-text r))))))

(fn rename-ada ((p : Pool.pool)) : string
  (with-conn p
    (lambda ((c : (Pool.conn Pool.out)))
      (match (Pool.query c "update users set name = 'lovelace' where name = 'ada'")
        ((Ok _)
         (let ((r (Pool.query c "select name from users order by id")))
           (tuple c (match r ((Ok ns) (String.concat " " ns)) ((Error e) (Pool.err-text e))))))
        ((Error e) (tuple c (^ "rename failed: " (Pool.err-text e))))))))

(fn run ((p : Pool.pool) (sql : string)) : string
  (with-conn p
    (lambda ((c : (Pool.conn Pool.out)))
      (let ((r (Pool.query c sql)))
        (tuple c
          (match r
            ((Ok rows) (String.concat " " rows))
            ((Error e) (^ "error: " (Pool.err-text e)))))))))
