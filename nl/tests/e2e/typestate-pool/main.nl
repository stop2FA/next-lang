(module Pool
  (sig
    (type pool)
    (type out)
    (type (conn s) once)
    (type db-err)
    (val err-text : (-> db-err string))
    (val acquire : (-> pool (conn out)))
    (val release : (-> pool (conn out) unit))
    (val discard : (-> pool (conn out) unit))
    (val query : (-> (c : (conn out)) string (result (list string) db-err)) (borrow c))
    (val healthy : (-> (c : (conn out)) bool) (borrow c))
    (val make : (-> unit pool))
    (val stats : (-> pool string)))
  (type pool
    (record (mutable free : (list int)) (mutable opened : int) (mutable broken : (list int)) (mutable users : (list string))
            (mutable log : (list string))))
  (type out unit)
  (type (conn s) once (record (cid : int) (home : pool)))
  (type db-err (record (text : string)))
  (fn err-text ((e : db-err)) : string (. e text))
  (fn note ((p : pool) (s : string)) : unit (set! (. p log) (:: s (. p log))))
  (fn make ((_u : unit)) : pool {free [] opened 0 broken [] users ["ada" "grace"] log []})
  (fn acquire ((p : pool)) : (conn out)
    (match (. p free)
      ((:: i rest) (do (set! (. p free) rest) (note p (^ "reuse " (Int.to_string i))) {cid i home p}))
      ([] (let ((i (+ (. p opened) 1)))
            (do (set! (. p opened) i) (note p (^ "open " (Int.to_string i))) {cid i home p})))))
  (fn release ((p : pool) (c : (conn out))) : unit
    (match c ({cid} (do (set! (. p free) (:: cid (. p free))) (note p (^ "release " (Int.to_string cid)))))))
  (fn discard ((p : pool) (c : (conn out))) : unit
    (match c ({cid} (note p (^ "discard " (Int.to_string cid))))))

  (fn query ((c : (conn out)) (sql : string)) : (result (list string) db-err) (borrow c)
    (let ((p (. c home)))
      (if (String.starts_with? sql "select pg_terminate")
        (do (set! (. p broken) (:: (. c cid) (. p broken))) (Error {text "server closed the connection unexpectedly"}))
        (if (String.starts_with? sql "update users set name = ")
          (do (set! (. p users) (List.map (lambda ((u : string)) (if (= u "ada") "lovelace" u)) (. p users))) (Ok []))
          (if (String.starts_with? sql "select name")
            (Ok (. p users))
            (Error {text (^ "syntax error at " sql)}))))))
  (fn healthy ((c : (conn out))) : bool (borrow c) (not (List.mem (. c cid) (. (. c home) broken))))
  (fn stats ((p : pool)) : string
    (^ (String.concat ", " (List.rev (. p log)))
       (^ "; free " (String.concat " " (List.map Int.to_string (. p free)))))))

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

(fn main ((env : Eio.env)) : unit
  (let ((p (Pool.make ())))
    (Eio.Flow.copy_string
      (^ (String.concat "\n"
           [(match (names p) ((Ok ns) (String.concat " " ns)) ((Error e) e))
            (rename-ada p)
            (run p "select pg_terminate_backend(pg_backend_pid())")
            (run p "selec name from users")
            (run p "select name from users")
            (Pool.stats p)])
         "\n")
      (Eio.Stdenv.stdout env))))
